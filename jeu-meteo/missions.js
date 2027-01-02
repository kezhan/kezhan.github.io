// La station météo : les missions des deux âges. Rien que des données ; jeu.js les joue, verifier.js les relit.
// Une manche = { type, q (la consigne), sc (le paysage avant), ap (le paysage après la bonne réponse), savoir (ce qu'on retient) }.
//   choix  : une seule bonne réponse parmi « options » (bon)            multi : toutes les bonnes à trouver (bons)
//   regle  : régler le thermomètre sur « cible » puis valider, ou l'amener sous « sous » / au-dessus de « dessus » (tab.k « bocal » : glace, eau, vapeur)
//   peins  : colorier l'arc-en-ciel, bande après bande                   ordre : toucher les étiquettes dans l'ordre
//   orbite : toucher la bonne Terre autour du Soleil                     carte : poser les pictogrammes du bulletin
//   cycle  : le cycle de l'eau à faire tourner dans le paysage (etapes : la liste d'étapes à suivre, CYCLE par défaut)
//   info   : observer, puis continuer                                    carte + libre : inventer son bulletin et le présenter
// D'une partie à l'autre, rien n'est tout à fait pareil : le jeu mélange les réponses de chaque manche, et
//   var     : des variantes de la manche (chacune remplace des champs) ; le jeu en tire une, pas la même que la dernière fois
//   suit    : la manche prend la variante de même rang que la manche d'avant (les deux parlent des mêmes mesures)
//   permute : (sur la mission) des groupes de manches dont l'ordre est tiré au hasard
//   q2      : la consigne quand la manche vient juste après une autre du même genre (« Et maintenant… »)
(function (racine) {
  'use strict';

  // Ce que montrent les boutons : un mot (lu à voix haute à 4 ans) et un dessin de dessin.js.
  var OPT = {
    soleil: 'le soleil', pluie: 'la pluie', neige: 'la neige', vent: 'le vent', orage: 'l’orage', arc: 'l’arc-en-ciel',
    printemps: 'le printemps', ete: 'l’été', automne: 'l’automne', hiver: 'l’hiver',
    chapeau: 'le chapeau de soleil', lunettes: 'les lunettes de soleil', maillot: 'le maillot de bain',
    cire: 'l’imperméable', bottes: 'les bottes de pluie', parapluie: 'le parapluie',
    bonnet: 'le bonnet', moufles: 'les moufles', manteau: 'le gros manteau', echarpe: 'l’écharpe',
    maison: 'la maison', arbre: 'l’arbre',
    rouge: 'rouge', jaune: 'jaune', vert: 'vert', violet: 'violet',
    cumulus: 'Cumulus', stratus: 'Stratus', cirrus: 'Cirrus', cumulonimbus: 'Cumulonimbus'
  };

  var T2 = ['soleil', 'pluie'], T4 = ['soleil', 'pluie', 'neige', 'vent'], T5 = ['soleil', 'pluie', 'neige', 'vent', 'orage'];
  var SAISONS = ['printemps', 'ete', 'automne', 'hiver'];
  var NUAGES = ['cumulus', 'stratus', 'cirrus', 'cumulonimbus'];
  var AIDE_TEMPS = {
    soleil: 'Ça, c’est le soleil : il est rond et jaune.', pluie: 'Ça, c’est la pluie : des gouttes d’eau qui tombent.',
    neige: 'Ça, c’est la neige : des flocons blancs.', vent: 'Ça, c’est le vent : de l’air qui souffle.',
    orage: 'Ça, c’est l’orage, avec son éclair.', arc: 'Ça, c’est l’arc-en-ciel.'
  };
  var AIDE_SAISON = {
    printemps: 'Ça, c’est le printemps : l’arbre est en fleurs.', ete: 'Ça, c’est l’été : l’arbre est tout vert, avec des fruits.',
    automne: 'Ça, c’est l’automne : les feuilles sont orange.', hiver: 'Ça, c’est l’hiver : l’arbre n’a plus de feuilles.'
  };

  /* ───────────────────────────── 4 ans ───────────────────────────── */
  var quatre = [
    { id: 'soleil-pluie', titre: 'Soleil et pluie', icone: 'soleil', permute: [[0, 1], [2, 3]], manches: [
      { type: 'choix', q: 'Fais briller le soleil !', sc: { t: 'nuages' }, options: T2, bon: 'soleil', aides: AIDE_TEMPS, ap: { t: 'soleil' }, savoir: 'Le soleil brille. Il nous donne de la lumière et de la chaleur. Mais on ne le regarde jamais en face !' },
      { type: 'choix', q: 'Fais tomber la pluie !', sc: { t: 'nuages' }, options: T2, bon: 'pluie', aides: AIDE_TEMPS, ap: { t: 'pluie' }, savoir: 'Il pleut ! La pluie tombe des nuages.' },
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', q2: 'Et maintenant, quel temps fait-il ?', sc: { t: 'soleil' }, options: T2, bon: 'soleil', aides: AIDE_TEMPS, savoir: 'Oui ! Il fait beau : le soleil brille dans le ciel bleu.' },
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', q2: 'Et maintenant, quel temps fait-il ?', sc: { t: 'pluie' }, options: T2, bon: 'pluie', aides: AIDE_TEMPS, savoir: 'Oui ! Il pleut : des gouttes d’eau tombent des nuages gris.' },
      { type: 'cycle', etapes: 'CYCLE4', q: 'Fabrique la pluie !', sc: { t: 'soleil', s: 'ete' } }
    ] },
    { id: 'neige-vent', titre: 'Neige et vent', icone: 'neige', permute: [[0, 1], [2, 3]], manches: [
      { type: 'choix', q: 'Fais tomber la neige !', sc: { t: 'nuages', s: 'hiver' }, options: T4, bon: 'neige', aides: AIDE_TEMPS, ap: { t: 'neige' }, savoir: 'Il neige ! La neige tombe quand il fait froid.' },
      { type: 'choix', q: 'Fais souffler le vent !', sc: { t: 'nuages', s: 'automne' }, options: T4, bon: 'vent', aides: AIDE_TEMPS, ap: { t: 'vent' }, savoir: 'Le vent souffle ! Le vent, c’est de l’air qui bouge.' },
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', q2: 'Et maintenant, quel temps fait-il ?', sc: { t: 'neige', s: 'hiver' }, options: T4, bon: 'neige', aides: AIDE_TEMPS, savoir: 'Oui ! Il neige. Tout devient blanc.' },
      { type: 'choix', q: 'Les feuilles s’envolent ! Qu’est-ce qui les pousse ?', sc: { t: 'vent', s: 'automne' }, options: T4, bon: 'vent', aides: AIDE_TEMPS, savoir: 'Oui ! C’est le vent qui pousse les feuilles.' },
      { type: 'regle', q: 'Fais venir le grand froid ! Fais descendre le thermomètre tout en bas, jusqu’au flocon.', sc: { t: 'nuages', s: 'printemps' }, tab: { k: 'thermo', v: 15, petit: 1 }, sous: 0,
        savoir: 'Brr ! Quand il fait très froid, l’eau de la flaque gèle et il neige.' },
      { type: 'regle', q: 'Maintenant, fais revenir la chaleur ! Fais monter le thermomètre tout en haut, jusqu’au soleil.', sc: { t: 'neige', s: 'hiver', gel: 1 }, tab: { k: 'thermo', v: -5, petit: 1 }, dessus: 30,
        savoir: 'Ouf, il fait chaud ! La glace a fondu et le soleil est revenu.' }
    ] },
    { id: 'habille', titre: 'Habille Lou', icone: 'bonnet', permute: [[0, 1, 2]], manches: [
      { type: 'multi', genre: 'habit', q: 'Il fait grand soleil. Habille Lou !', sc: { t: 'soleil', vue: 'lou' }, options: ['chapeau', 'bonnet', 'lunettes', 'bottes'], bons: ['chapeau', 'lunettes'],
        aides: { bonnet: 'Le bonnet tient chaud. Au soleil, Lou aurait trop chaud !', bottes: 'Les bottes, c’est pour la pluie. Aujourd’hui, il n’y a pas de flaques.' }, savoir: 'Un chapeau, des lunettes, et un peu de crème solaire : Lou est bien protégé du soleil.' },
      { type: 'multi', genre: 'habit', q: 'Il pleut. Habille Lou !', sc: { t: 'pluie', vue: 'lou' }, options: ['cire', 'chapeau', 'bottes', 'maillot'], bons: ['cire', 'bottes'],
        aides: { chapeau: 'Le chapeau de soleil serait tout mouillé !', maillot: 'Le maillot de bain, c’est pour se baigner quand il fait chaud.' }, savoir: 'Avec l’imperméable et les bottes, Lou reste au sec.' },
      { type: 'multi', genre: 'habit', q: 'Il neige. Habille Lou !', sc: { t: 'neige', s: 'hiver', vue: 'lou' }, options: ['bonnet', 'maillot', 'moufles', 'manteau'], bons: ['bonnet', 'moufles', 'manteau'],
        aides: { maillot: 'Brrr ! En maillot de bain dans la neige, Lou aurait trop froid.' }, savoir: 'Bonnet, moufles et gros manteau : Lou a bien chaud.' }
    ] },
    { id: 'orage', titre: 'L’orage', icone: 'orage', manches: [
      { type: 'choix', q: 'Fais gronder l’orage !', sc: { t: 'nuages' }, options: T5, bon: 'orage', aides: AIDE_TEMPS, ap: { t: 'orage' }, savoir: 'C’est l’orage ! On voit l’éclair, puis on entend le tonnerre.' },
      { type: 'choix', q: 'Pendant l’orage, où Lou se met-il à l’abri ?', sc: { t: 'orage' }, options: ['arbre', 'maison'], bon: 'maison',
        aides: { arbre: 'Jamais sous un arbre pendant l’orage : la foudre peut tomber dessus.' }, savoir: 'Oui ! Dès qu’on entend le tonnerre, on rentre à la maison.' },
      { type: 'choix', q: 'Regarde dehors : un éclair ! Quel temps fait-il ?', sc: { t: 'orage' }, options: T5, bon: 'orage', aides: AIDE_TEMPS, savoir: 'Oui ! C’est l’orage : le ciel est tout noir et l’éclair brille.' },
      { type: 'choix', q: 'L’orage est fini. Fais revenir le soleil !', sc: { t: 'pluie' }, options: T5, bon: 'soleil', aides: AIDE_TEMPS, ap: { t: 'soleil' }, savoir: 'Le soleil est revenu ! On attend encore un bon moment sans tonnerre, puis on peut ressortir.' }
    ] },
    { id: 'arc', titre: 'L’arc-en-ciel', icone: 'arc', permute: [[2, 3]], manches: [
      { type: 'multi', genre: 'temps', q: 'Pour faire un arc-en-ciel, il faut deux choses. Trouve-les !', sc: { t: 'nuages' }, options: ['soleil', 'neige', 'pluie'], bons: ['soleil', 'pluie'],
        aides: { neige: 'Pas la neige. Il faut des gouttes d’eau, et de la lumière.' }, ap: { t: 'pluie', arc: 1 }, savoir: 'Le soleil éclaire les gouttes de pluie : voilà l’arc-en-ciel !' },
      { type: 'peins', q: 'Colorie l’arc-en-ciel ! Une bande montre sa couleur : touche la même en bas.', sc: { t: 'pluie', arc: 1 },
        savoir: 'Rouge, orange, jaune, vert, bleu, indigo, violet : les sept couleurs de l’arc-en-ciel, toujours dans le même ordre.' },
      { type: 'choix', genre: 'couleur', q: 'Quelle couleur est tout en haut de l’arc-en-ciel ?', q2: 'Et quelle couleur est tout en haut ?', sc: { t: 'pluie', arc: 1 }, options: ['vert', 'rouge', 'violet'], bon: 'rouge',
        aides: { vert: 'Le vert est au milieu de l’arc-en-ciel. Cherche la couleur tout en haut, à l’extérieur de l’arc.', violet: 'Le violet est tout en bas. Cherche la couleur tout en haut, à l’extérieur de l’arc.' }, savoir: 'Oui ! Le rouge est toujours tout en haut de l’arc-en-ciel.' },
      { type: 'choix', genre: 'couleur', q: 'Quelle couleur est tout en bas de l’arc-en-ciel ?', q2: 'Et quelle couleur est tout en bas ?', sc: { t: 'pluie', arc: 1 }, options: ['violet', 'jaune', 'rouge'], bon: 'violet',
        aides: { jaune: 'Le jaune est au milieu de l’arc-en-ciel. Cherche la couleur tout en bas, à l’intérieur de l’arc.', rouge: 'Le rouge est tout en haut. Cherche la couleur tout en bas, à l’intérieur de l’arc.' }, savoir: 'Oui ! Le violet est toujours tout en bas, à l’intérieur de l’arc.' },
      { type: 'choix', q: 'Qu’est-ce qu’on voit dans le ciel ?', sc: { t: 'pluie', arc: 1 }, options: ['neige', 'arc', 'orage'], bon: 'arc', aides: AIDE_TEMPS, savoir: 'Un arc-en-ciel ! Le rouge est en haut, le violet est en bas.' }
    ] },
    { id: 'saisons', titre: 'Les quatre saisons', icone: 'automne', manches: [
      { type: 'choix', q: 'Au printemps, l’arbre est en fleurs. Trouve le printemps !', sc: { t: 'soleil', s: 'hiver' }, options: SAISONS, bon: 'printemps', aides: AIDE_SAISON, ap: { s: 'printemps' }, savoir: 'C’est le printemps : les fleurs poussent.' },
      { type: 'choix', q: 'En été, il fait chaud. L’arbre est vert, avec des fruits. Trouve l’été !', sc: { t: 'soleil', s: 'printemps' }, options: SAISONS, bon: 'ete', aides: AIDE_SAISON, ap: { s: 'ete' }, savoir: 'C’est l’été : il fait chaud, les fruits sont mûrs.' },
      { type: 'choix', q: 'En automne, les feuilles deviennent orange et tombent. Trouve l’automne !', sc: { t: 'soleil', s: 'ete' }, options: SAISONS, bon: 'automne', aides: AIDE_SAISON, ap: { s: 'automne', t: 'vent' }, savoir: 'C’est l’automne : les feuilles tombent.' },
      { type: 'choix', q: 'En hiver, l’arbre n’a plus de feuilles. Trouve l’hiver !', sc: { t: 'nuages', s: 'automne' }, options: SAISONS, bon: 'hiver', aides: AIDE_SAISON, ap: { s: 'hiver', t: 'neige' }, savoir: 'C’est l’hiver : il fait froid. Certains arbres, comme le sapin, restent verts.' },
      { type: 'choix', q: 'Après l’hiver, quelle saison revient ?', sc: { t: 'soleil', s: 'hiver' }, options: SAISONS, bon: 'printemps', aide: 'Après l’hiver, les fleurs reviennent. Cherche l’arbre en fleurs.', ap: { s: 'printemps' }, savoir: 'Oui ! Après l’hiver revient le printemps.' }
    ] },
    { id: 'valise', titre: 'La valise de Lou', icone: 'parapluie', permute: [[0, 1, 2]], manches: [
      { type: 'multi', genre: 'habit', q: 'C’est l’hiver, il neige. Trouve tout ce qui tient chaud !', sc: { t: 'neige', s: 'hiver', vue: 'lou' }, options: ['bonnet', 'maillot', 'moufles', 'chapeau', 'manteau', 'echarpe'], bons: ['bonnet', 'moufles', 'manteau', 'echarpe'],
        aides: { maillot: 'Brrr ! Le maillot de bain, ce n’est pas pour la neige.', chapeau: 'Le chapeau de soleil ne tient pas chaud. Il faut un bonnet.' }, savoir: 'Bonnet, moufles, manteau et écharpe : Lou est prêt pour la neige !' },
      { type: 'multi', genre: 'habit', q: 'C’est l’été, grand soleil. Lou va à la plage !', sc: { t: 'soleil', s: 'ete', vue: 'lou' }, options: ['manteau', 'chapeau', 'bottes', 'lunettes', 'bonnet', 'maillot'], bons: ['chapeau', 'lunettes', 'maillot'],
        aides: { manteau: 'Avec un gros manteau en été, Lou aurait bien trop chaud !', bottes: 'Les bottes, c’est pour la pluie.', bonnet: 'Le bonnet, c’est pour l’hiver.' }, savoir: 'Chapeau, lunettes et maillot de bain : Lou est prêt pour la plage !' },
      { type: 'multi', genre: 'habit', q: 'C’est l’automne, il pleut. Lou veut rester au sec !', sc: { t: 'pluie', s: 'automne', vue: 'lou' }, options: ['lunettes', 'cire', 'maillot', 'bottes', 'chapeau', 'parapluie'], bons: ['cire', 'bottes', 'parapluie'],
        aides: { lunettes: 'Pas besoin de lunettes de soleil : le soleil est caché.', maillot: 'Le maillot de bain, c’est pour la plage.', chapeau: 'Le chapeau de soleil serait tout mouillé !' }, savoir: 'Imperméable, bottes et parapluie : Lou peut sauter dans les flaques !' }
    ] },
    { id: 'chef', titre: 'Chef de la station', icone: 'etoile', permute: [[0, 1, 2, 3]], manches: [
      { type: 'choix', q: 'Les feuilles s’envolent ! Qu’est-ce qui les pousse ?', sc: { t: 'vent', s: 'automne' }, options: T5, bon: 'vent', aides: AIDE_TEMPS, savoir: 'Oui ! Le vent souffle fort.' },
      { type: 'choix', q: 'Il fait très froid et le ciel est gris. Que va-t-il tomber ?', sc: { t: 'nuages', s: 'hiver' }, options: ['soleil', 'neige', 'arc'], bon: 'neige',
        aide: 'Quand il fait très froid, ce sont des flocons blancs qui tombent.', ap: { t: 'neige' }, savoir: 'Oui ! Quand il fait très froid, il neige.' },
      { type: 'choix', q: 'Regarde l’arbre. Quelle saison est-ce ?', sc: { t: 'soleil', s: 'automne' }, options: SAISONS, bon: 'automne', aides: AIDE_SAISON, savoir: 'Oui ! Les feuilles sont orange : c’est l’automne.' },
      { type: 'multi', genre: 'temps', q: 'Fabrique un arc-en-ciel !', sc: { t: 'nuages' }, options: T5, bons: ['soleil', 'pluie'],
        aide: 'Pour l’arc-en-ciel, il faut des gouttes de pluie et la lumière du soleil.', ap: { t: 'pluie', arc: 1 }, savoir: 'Du soleil et de la pluie : voilà l’arc-en-ciel !' },
      { type: 'multi', genre: 'habit', q: 'Il pleut. Habille Lou !', sc: { t: 'pluie', vue: 'lou' }, options: ['bonnet', 'bottes', 'lunettes', 'cire', 'parapluie', 'maillot'], bons: ['bottes', 'cire', 'parapluie'],
        aides: { bonnet: 'Le bonnet, c’est pour quand il fait très froid.', lunettes: 'Pas besoin de lunettes de soleil : le soleil est caché.', maillot: 'Le maillot de bain, c’est pour la plage.' }, savoir: 'Bravo, chef ! Tu connais tous les temps.' }
    ] }
  ];

  /* ───────────────────────────── 7 ans ───────────────────────────── */
  var LIRE = 'Regarde où s’arrête le liquide rouge, puis lis le nombre en face. Chaque petit trait vaut 1 degré.';
  var CELSIUS = ' Le thermomètre mesure la température en degrés Celsius (°C).';
  // Les fabriques de variantes : les mêmes exercices avec d'autres mesures.
  function traits(v, mot) { var d = Math.floor(v / 10) * 10; return { tab: { k: 'thermo', v: v }, bon: v + ' °C', aide: 'Pars du ' + d + ' et compte les petits traits jusqu’en haut du liquide : il y en a ' + (v - d) + '.', savoir: v + ' °C : ' + mot }; }
  function ecart(a, b, faux) {
    var e = b - a;
    return { q: 'Ce matin, il faisait ' + a + ' °C (le repère bleu). Regarde maintenant. De combien de degrés la température a-t-elle augmenté ?', tab: { k: 'thermo', v: b, repere: a },
      options: [faux[0] + ' degrés', e + ' degrés', faux[1] + ' degrés'], bon: e + ' degrés', aide: 'Il fait maintenant ' + b + ' °C. Pour aller de ' + a + ' à ' + b + ', compte les degrés : ' + b + ' − ' + a + '.',
      savoir: 'De ' + a + ' °C à ' + b + ' °C, la température a augmenté de ' + e + ' degrés. Il fait souvent plus chaud l’après-midi que le matin.' };
  }
  function nuit(s, b) {
    var c = b - s;
    return { q: 'Ce soir, il fait ' + s + ' °C. Pendant la nuit, la température baisse de ' + b + ' degrés. Règle le thermomètre sur la température de la nuit.', tab: { k: 'thermo', v: s }, cible: -c,
      aide: 'Descends de ' + s + ' degrés pour arriver à 0, puis encore de ' + c + ' degrés sous zéro.', savoir: s + ' − ' + b + ' = −' + c + '. À −' + c + ' °C, il gèle : s’il tombe quelque chose, ce sera sans doute de la neige.' };
  }
  var ENTRE = { 45: ['nord-est', 'N (nord)', 'E (est)', 'le nord', 'l’est'], 135: ['sud-est', 'S (sud)', 'E (est)', 'le sud', 'l’est'], 225: ['sud-ouest', 'S (sud)', 'O (ouest)', 'le sud', 'l’ouest'], 315: ['nord-ouest', 'N (nord)', 'O (ouest)', 'le nord', 'l’ouest'] };
  function entre(dir) {
    var e = ENTRE[dir];
    return { tab: { k: 'girouette', dir: dir }, bon: 'du ' + e[0], aide: 'La pointe est entre le ' + e[1] + ' et le ' + e[2] + ' : on colle les deux mots, en disant toujours nord ou sud en premier.', savoir: 'Entre ' + e[3] + ' et ' + e[4] + ', c’est le ' + e[0] + '.' };
  }
  function lire(mm, autres) { return { tab: { k: 'pluvio', mm: mm }, options: [autres[0] + ' mm', mm + ' mm', autres[1] + ' mm'], bon: mm + ' mm', savoir: mm + ' mm. On mesure la hauteur de pluie en millimètres (mm).' }; }
  function milieu(mm) {
    var d = mm - 5;
    return { tab: { k: 'pluvio', mm: mm }, options: [d + ' mm', mm + ' mm', (d + 10) + ' mm'], bon: mm + ' mm', aide: 'L’eau s’arrête entre ' + d + ' et ' + (d + 10) + ', sur le trait du milieu : chaque petit trait vaut 5 mm.', savoir: mm + ' mm : juste entre ' + d + ' et ' + (d + 10) + '.' };
  }
  function semaine(a, b, c) {      // trois jours de pluie : [la manche « quel jour ? », la manche « combien en tout ? »]
    var J = [['lundi', a], ['mardi', b], ['mercredi', c]], max = J.slice().sort(function (x, y) { return y[1] - x[1]; })[0], tot = a + b + c;
    return [{ tab: { k: 'jours', jours: J }, bon: max[0], savoir: max[0].charAt(0).toUpperCase() + max[0].slice(1) + ' : ' + max[1] + ' mm. Plus l’eau monte haut, plus il a plu.' },
      { tab: { k: 'jours', jours: J }, options: [(tot - 10) + ' mm', tot + ' mm', (tot + 10) + ' mm'], bon: tot + ' mm', aide: 'Lis chaque pluviomètre, puis additionne : ' + a + ' + ' + b + ' + ' + c + '.', savoir: a + ' + ' + b + ' + ' + c + ' = ' + tot + ' mm en trois jours.' }];
  }
  var SEMAINES = [semaine(5, 20, 10), semaine(15, 5, 25), semaine(25, 10, 15)];
  function litres(mm, seaux) {
    return { q: '1 mm de pluie, c’est 1 litre d’eau tombé sur chaque mètre carré de sol. Il est tombé ' + mm + ' mm. Combien de litres sur 1 mètre carré ?', tab: { k: 'pluvio', mm: mm },
      options: [(mm / 10) + ' litre' + (mm > 10 ? 's' : ''), mm + ' litres', (mm * 10) + ' litres'], bon: mm + ' litres', aide: '1 mm donne 1 litre. Alors ' + mm + ' mm donnent ' + mm + ' fois plus.', savoir: mm + ' mm de pluie = ' + mm + ' litres d’eau sur chaque mètre carré : ' + seaux + ' !' };
  }
  // Les relevés d'une semaine : la courbe des températures du matin et les barres de pluie. « calc » dit comment retrouver la réponse (verifier.js refait le calcul).
  var JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
  function Maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function moins(v) { return v < 0 ? '−' + (-v) : String(v); }
  function et(v, test) { return JOURS.filter(function (j, i) { return test(v[i]); }).join(' et '); }
  var COURBE = 'Voici la température relevée chaque matin, à 8 heures. ';
  function plusFroid(v, faux) {
    var i = v.indexOf(Math.min.apply(null, v));
    return { q: COURBE + 'Quel matin a-t-il fait le plus froid ?', tab: { k: 'courbe', v: v }, calc: 'min', options: [JOURS[faux[0]], JOURS[i], JOURS[faux[1]]], bon: JOURS[i],
      aide: 'Cherche le point le plus bas de la courbe, puis lis le jour écrit en dessous.', savoir: Maj(JOURS[i]) + ' : ' + moins(v[i]) + ' °C, le point le plus bas de la courbe. Sous zéro, plus le nombre après le « moins » est grand, plus il fait froid.' };
  }
  function gelees(v, faux) {
    var b = et(v, function (x) { return x < 0; });
    return { q: COURBE + 'Quels matins a-t-il gelé ?', tab: { k: 'courbe', v: v }, calc: 'neg', options: [faux[0], b, faux[1]], bon: b,
      aide: 'Il gèle quand la température est sous 0 °C : cherche les points dans la zone bleue, sous la ligne du zéro.', savoir: Maj(b) + ' : les deux points sont sous la ligne du zéro. Ces matins-là, les flaques étaient gelées.' };
  }
  function remontee(v, a, b, faux) {
    var e = v[b] - v[a];
    return { q: COURBE + 'De ' + JOURS[a] + ' à ' + JOURS[b] + ', de combien de degrés la température est-elle montée ?', tab: { k: 'courbe', v: v }, calc: 'ecart:' + a + '-' + b, options: [faux[0] + ' degrés', e + ' degrés', faux[1] + ' degrés'], bon: e + ' degrés',
      aide: Maj(JOURS[a]) + ', il faisait ' + moins(v[a]) + ' °C, et ' + JOURS[b] + ' ' + v[b] + ' °C. Compte d’abord de ' + moins(v[a]) + ' à 0, puis de 0 à ' + v[b] + '.',
      savoir: 'De ' + moins(v[a]) + ' à 0, il y a ' + (-v[a]) + ' degrés. De 0 à ' + v[b] + ', il y en a ' + v[b] + '. En tout : ' + e + ' degrés.' };
  }
  var BARRES = 'Voici la pluie de toute une semaine. ';
  function joursSecs(v, faux) {
    var b = et(v, function (x) { return x === 0; });
    return { q: BARRES + 'Quels jours n’a-t-il pas plu du tout ?', tab: { k: 'barres', v: v }, calc: 'zeros', options: [faux[0], b, faux[1]], bon: b,
      aide: 'Quand il ne pleut pas, le pluviomètre reste vide : il n’y a pas de barre au-dessus du jour.', savoir: Maj(b) + ' : pas de barre, 0 mm. Le pluviomètre est resté vide.' };
  }
  function hauteur(v, k, faux) {
    var bas = Math.floor(v[k] / 4) * 4;
    return { q: BARRES + 'Combien de millimètres est-il tombé ' + JOURS[k] + ' ?', tab: { k: 'barres', v: v }, calc: 'val:' + k, options: [faux[0] + ' mm', v[k] + ' mm', faux[1] + ' mm'], bon: v[k] + ' mm',
      aide: 'Pars du haut de la barre de ' + JOURS[k] + ' et suis la ligne jusqu’aux nombres, à gauche. D’une ligne à la suivante, on monte de 2 mm.',
      savoir: v[k] + ' mm : le haut de la barre de ' + JOURS[k] + ' arrive ' + (v[k] % 4 ? 'sur la ligne entre ' + bas + ' et ' + (bas + 4) : 'juste sur la ligne du ' + v[k]) + '.' };
  }
  function plusArrose(v, faux) {
    var i = v.indexOf(Math.max.apply(null, v));
    return { q: BARRES + 'Quel jour a-t-il plu le plus ?', tab: { k: 'barres', v: v }, calc: 'max', options: [JOURS[faux[0]], JOURS[i], JOURS[faux[1]]], bon: JOURS[i],
      aide: 'Plus il a plu, plus la barre est haute. Cherche la barre la plus haute.', savoir: Maj(JOURS[i]) + ' : la barre la plus haute, ' + v[i] + ' mm.' };
  }
  var T_A = [3, 1, -2, -4, 1, 4, 6], T_B = [2, -1, -5, -3, 0, 3, 5], T_C = [5, 2, 1, -3, -1, 2, 4];
  var P_A = [4, 0, 10, 8, 0, 16, 2], P_B = [6, 12, 0, 2, 18, 0, 8], P_C = [0, 14, 6, 0, 4, 10, 20];
  var LA = { nord: 'au nord', sud: 'au sud', est: 'à l’est', ouest: 'à l’ouest' }, DU = { soleil: 'du soleil', pluie: 'de la pluie', neige: 'de la neige', vent: 'du vent', orage: 'de l’orage' };
  function carte2(nord, sud) { return { q: 'Prépare la carte : ' + DU[nord] + ' au nord, ' + DU[sud] + ' au sud.', bulletin: { nord: nord, sud: sud } }; }
  function carte4(est, ouest, sud, nord) { return { q: 'Bulletin du jour : ' + est + ' à l’est, ' + ouest + ' à l’ouest, ' + sud + ' au sud et ' + nord + ' au nord.', bulletin: { est: est, ouest: ouest, sud: sud, nord: nord } }; }
  function enigme(froid, soleil, pluie, orage) {
    var b = { centre: 'neige' }; b[soleil] = 'soleil'; b[pluie] = 'pluie'; b[orage] = 'orage';
    return { q: 'Au centre, sur la montagne, il fait −' + froid + ' °C et de gros nuages arrivent. ' + Maj(LA[soleil]) + ', pas un nuage. ' + Maj(LA[pluie]) + ', de grosses gouttes. ' + Maj(LA[orage]) + ', des éclairs.', bulletin: b,
      indices: { centre: 'À −' + froid + ' °C, il fait trop froid pour la pluie : ce sont des flocons qui tombent.' } };
  }
  function pousse(vent, autre) {   // le vent vient de « vent » : la pluie, qui est de ce côté, part vers « autre »
    var m = {}; m[vent] = 'pluie'; m.sud = 'soleil';
    return { q: 'Le vent souffle de l’' + vent + '. Demain, vers où ira la pluie qui est à l’' + vent + ' de l’île ?', tab: { k: 'carte', montre: m }, options: ['Vers l’océan, encore plus à l’' + vent, 'Vers le centre, puis vers l’' + autre, 'Elle ne bougera pas'], bon: 'Vers le centre, puis vers l’' + autre,
      aide: 'Le vent d’' + vent + ' vient de l’' + vent + ' : il pousse les nuages devant lui, vers l’' + autre + '.' };
  }
  function tonnerre(sec, autres) {
    var km = sec / 3;
    return { tab: { k: 'compte', sec: sec }, options: [autres[0] + ' km', km + ' km', autres[1] + ' km'], bon: km + ' km', aide: 'Tu as compté ' + sec + ' secondes. Le son fait 1 km toutes les 3 secondes : combien de fois 3 dans ' + sec + ' ?', savoir: sec + ' secondes ÷ 3 = ' + km + ' km. Plus on compte longtemps, plus l’orage est loin. Mais dès qu’on entend le tonnerre, on se met à l’abri.' };
  }
  var sept = [
    { id: 'thermo', titre: 'Le thermomètre', icone: 'thermo', manches: [
      { type: 'choix', q: 'Lis le thermomètre. Quelle température fait-il ?', aide: LIRE, var: [
        { tab: { k: 'thermo', v: 20 }, sc: { t: 'soleil', s: 'printemps' }, options: ['10 °C', '20 °C', '30 °C'], bon: '20 °C', savoir: '20 °C : une douce journée.' + CELSIUS },
        { tab: { k: 'thermo', v: 10 }, sc: { t: 'nuages', s: 'automne' }, options: ['0 °C', '10 °C', '20 °C'], bon: '10 °C', savoir: '10 °C : il fait frais, on met une veste.' + CELSIUS },
        { tab: { k: 'thermo', v: 30 }, sc: { t: 'soleil', s: 'ete' }, options: ['20 °C', '30 °C', '40 °C'], bon: '30 °C', savoir: '30 °C : une chaude journée d’été.' + CELSIUS }] },
      { type: 'choix', q: 'C’est un matin d’hiver. Quelle température fait-il ?', sc: { t: 'nuages', s: 'hiver' }, ap: { gel: 1 },
        aide: 'Le liquide s’arrête sous le zéro : la température est négative, on dit « moins ». Lis le nombre en face du haut du liquide.', var: [
        { tab: { k: 'thermo', v: -5 }, options: ['5 °C', '−5 °C', '−15 °C'], bon: '−5 °C', savoir: '−5 °C, « moins cinq » : il fait plus froid que zéro. Il gèle.' },
        { tab: { k: 'thermo', v: -10 }, options: ['10 °C', '−10 °C', '−20 °C'], bon: '−10 °C', savoir: '−10 °C, « moins dix » : il fait bien plus froid que zéro. Il gèle fort.' },
        { tab: { k: 'thermo', v: -15 }, options: ['15 °C', '−5 °C', '−15 °C'], bon: '−15 °C', savoir: '−15 °C, « moins quinze » : il fait bien plus froid que zéro. Il gèle très fort.' }] },
      { type: 'regle', q: 'Règle le thermomètre sur la température où l’eau se change en glace.', sc: { t: 'nuages', s: 'hiver' }, cible: 0,
        aide: 'L’eau gèle à 0 °C. Amène le haut du liquide rouge juste en face du 0.', ap: { gel: 1 }, savoir: 'À 0 °C, l’eau gèle : la flaque devient de la glace.',
        var: [{ tab: { k: 'thermo', v: 12 } }, { tab: { k: 'thermo', v: 7 } }, { tab: { k: 'thermo', v: 16 } }, { tab: { k: 'thermo', v: -6 }, sc: { t: 'nuages', s: 'hiver', gel: 1 } }] },
      { type: 'choix', q: 'C’est l’été. Lis bien les petits traits : quelle température fait-il ?', sc: { t: 'soleil', s: 'ete' }, options: ['23 °C', '27 °C', '32 °C'],
        var: [traits(27, 'il fait chaud, on cherche l’ombre.'), traits(23, 'il fait bon, c’est parfait pour jouer dehors.'), traits(32, 'il fait très chaud. On boit beaucoup d’eau et on reste à l’ombre.')] },
      { type: 'choix', sc: { t: 'soleil', s: 'automne' }, var: [ecart(4, 15, [9, 19]), ecart(6, 18, [14, 24]), ecart(3, 12, [7, 15]), ecart(8, 21, [11, 29])] },
      { type: 'regle', sc: { t: 'nuages', s: 'hiver' }, ap: { gel: 1, t: 'neige' }, var: [nuit(5, 8), nuit(3, 7), nuit(4, 6), nuit(2, 7)] },
      { type: 'choix', sc: { t: 'nuages', s: 'hiver', gel: 1 },
        var: [plusFroid(T_B, [1, 3]), gelees(T_A, ['lundi et mardi', 'samedi et dimanche']), remontee(T_A, 3, 6, [2, 6]), gelees(T_C, ['mercredi et jeudi', 'lundi et dimanche']), remontee(T_B, 2, 6, [5, 8]), plusFroid(T_C, [2, 4])] }
    ] },
    { id: 'girouette', titre: 'La girouette', icone: 'girouette', manches: [
      { type: 'choix', q: 'La flèche de la girouette montre d’où vient le vent. D’où vient-il ?', sc: { t: 'vent' }, options: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], var: [
        { tab: { k: 'girouette', dir: 0 }, bon: 'du nord', aide: 'Regarde la pointe de la flèche : elle est tournée vers le N, le nord.', savoir: 'Un vent du nord vient du nord. On nomme toujours le vent par l’endroit d’où il vient.' },
        { tab: { k: 'girouette', dir: 90 }, bon: 'de l’est', aide: 'Regarde la pointe de la flèche : elle est tournée vers le E, l’est.', savoir: 'Un vent d’est vient de l’est. On nomme toujours le vent par l’endroit d’où il vient.' }] },
      { type: 'choix', q: 'Le vent a tourné. D’où vient-il maintenant ?', sc: { t: 'vent' }, options: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], var: [
        { tab: { k: 'girouette', dir: 270 }, bon: 'de l’ouest', aide: 'La pointe de la flèche montre le O : c’est l’ouest, à gauche sur la rose des vents.', savoir: 'En France, le vent d’ouest arrive de l’océan Atlantique : il apporte souvent des nuages et de la pluie.' },
        { tab: { k: 'girouette', dir: 180 }, bon: 'du sud', aide: 'La pointe de la flèche montre le S : c’est le sud, en bas sur la rose des vents.', savoir: 'En France, le vent du sud arrive des pays chauds qui bordent la mer Méditerranée : il apporte souvent de l’air doux.' }] },
      { type: 'choix', q: 'La flèche s’arrête entre deux lettres. D’où vient le vent ?', sc: { t: 'vent' }, options: ['du nord-est', 'du sud-est', 'du sud-ouest', 'du nord-ouest'], var: [entre(135), entre(45), entre(225), entre(315)] },
      { type: 'choix', sc: { t: 'vent' }, var: [
        { q: 'Le vent vient de l’ouest. Vers où pousse-t-il les nuages ?', tab: { k: 'girouette', dir: 270, nuages: 1 }, options: ['vers l’ouest', 'vers le nord', 'vers l’est'], bon: 'vers l’est',
          aide: 'Le vent part de l’ouest et traverse tout le ciel : il emporte les nuages de l’autre côté.', savoir: 'Le vent d’ouest pousse les nuages vers l’est : ils vont à l’opposé de la pointe de la flèche.' },
        { q: 'Le vent vient de l’est. Vers où pousse-t-il les nuages ?', tab: { k: 'girouette', dir: 90, nuages: -1 }, options: ['vers l’est', 'vers le sud', 'vers l’ouest'], bon: 'vers l’ouest',
          aide: 'Le vent part de l’est et traverse tout le ciel : il emporte les nuages de l’autre côté.', savoir: 'Le vent d’est pousse les nuages vers l’ouest : ils vont à l’opposé de la pointe de la flèche.' }] },
      { type: 'choix', options: ['Elle monte', 'Elle baisse', 'Elle ne change pas'], var: [
        { q: 'En France, le vent du nord arrive des régions polaires. Quand il souffle, que fait en général la température ?', tab: { k: 'girouette', dir: 0 }, sc: { t: 'vent', s: 'hiver' }, bon: 'Elle baisse',
          aide: 'Près du pôle Nord, l’air est glacé. Le vent du nord apporte cet air froid jusqu’à nous.', savoir: 'Le vent du nord apporte de l’air froid : en général, la température baisse.' },
        { q: 'En France, le vent du sud arrive des pays chauds qui bordent la mer Méditerranée. Quand il souffle, que fait en général la température ?', tab: { k: 'girouette', dir: 180 }, sc: { t: 'vent', s: 'ete' }, bon: 'Elle monte',
          aide: 'Au sud, près de la Méditerranée et du désert du Sahara, l’air est chaud. Le vent du sud apporte cet air chaud jusqu’à nous.', savoir: 'Le vent du sud apporte de l’air chaud : en général, la température monte.' }] },
      { type: 'choix', q: 'À côté de la girouette, les petites coupelles de l’anémomètre tournent très vite. Qu’est-ce que cela veut dire ?', tab: { k: 'girouette', dir: 225 }, sc: { t: 'vent' }, options: ['Il va faire chaud', 'Le vent souffle fort', 'Il va pleuvoir'], bon: 'Le vent souffle fort',
        aide: 'C’est le vent qui pousse les coupelles. Plus il souffle fort, plus elles tournent vite.', savoir: 'L’anémomètre mesure la vitesse du vent. La girouette, elle, montre d’où il vient.' }
    ] },
    { id: 'pluvio', titre: 'Le pluviomètre', icone: 'pluvio', manches: [
      { type: 'choix', q: 'Le pluviomètre recueille la pluie. Combien de millimètres d’eau est-il tombé ?', sc: { t: 'pluie' }, aide: 'Regarde la surface de l’eau, puis lis le nombre en face.', var: [lire(10, [5, 20]), lire(20, [10, 40]), lire(30, [20, 40]), lire(40, [20, 50])] },
      { type: 'choix', q: 'Nouvelle averse ! Combien de millimètres cette fois ?', sc: { t: 'pluie' }, var: [milieu(35), milieu(15), milieu(25), milieu(45)] },
      { type: 'choix', q: 'On a vidé le pluviomètre chaque soir. Quel jour a-t-il plu le plus ?', sc: { t: 'nuages' }, options: ['lundi', 'mardi', 'mercredi'], fixe: 1,
        aide: 'Cherche le pluviomètre où l’eau monte le plus haut.', var: SEMAINES.map(function (s) { return s[0]; }) },
      { type: 'choix', q: 'Combien de pluie est-il tombé en tout pendant ces trois jours ?', sc: { t: 'nuages' }, suit: 1, var: SEMAINES.map(function (s) { return s[1]; }) },
      { type: 'choix', sc: { t: 'nuages' }, var: [joursSecs(P_A, ['lundi et dimanche', 'mercredi et samedi']), hauteur(P_B, 1, [10, 16]), plusArrose(P_C, [1, 5]), hauteur(P_A, 3, [6, 12]), joursSecs(P_C, ['mardi et dimanche', 'mercredi et vendredi']), plusArrose(P_B, [1, 6])] },
      { type: 'choix', sc: { t: 'pluie' }, var: [litres(10, 'un grand seau'), litres(20, 'deux grands seaux'), litres(30, 'trois grands seaux')] },
      { type: 'choix', q: 'Où faut-il installer le pluviomètre pour bien mesurer la pluie ?', tab: { k: 'pluvio', mm: 0 }, sc: { t: 'nuages' }, options: ['Sous un arbre', 'Dehors, loin des arbres et des murs', 'Sous le toit de la station'], bon: 'Dehors, loin des arbres et des murs',
        aide: 'Un arbre, un mur ou un toit arrêtent une partie des gouttes. Le pluviomètre doit recevoir toute la pluie.', savoir: 'En terrain dégagé, rien n’arrête les gouttes : la mesure est juste.' }
    ] },
    { id: 'cycle', titre: 'Le cycle de l’eau', icone: 'cycle', manches: [
      { type: 'regle', q: 'Voici de l’eau à 20 °C. Refroidis-la jusqu’à ce qu’elle gèle : fais glisser le thermomètre, ou touche les boutons.', sc: { t: 'nuages', s: 'hiver' }, tab: { k: 'bocal', v: 20 }, sous: 0, ap: { gel: 1 },
        savoir: 'À 0 °C, l’eau gèle : elle devient solide. C’est de la glace.' },
      { type: 'regle', q: 'Réchauffe la glace pour la faire fondre, mais sans faire bouillir l’eau.', sc: { t: 'nuages', s: 'hiver', gel: 1 }, tab: { k: 'bocal', v: -15 }, dessus: 5, sous: 95, ap: { gel: 0, t: 'soleil', s: 'printemps' },
        aide: 'Trop chaud : l’eau bout ! Refroidis-la un peu pour qu’elle reste liquide.', savoir: 'Au-dessus de 0 °C, la glace fond : l’eau redevient liquide.' },
      { type: 'regle', q: 'Maintenant, chauffe l’eau jusqu’à ce qu’elle bouille !', sc: { t: 'soleil', s: 'ete' }, tab: { k: 'bocal', v: 20 }, dessus: 100,
        savoir: 'À 100 °C, l’eau bout : elle se change en vapeur d’eau, un gaz invisible. Le petit nuage blanc au-dessus, ce sont déjà des gouttelettes. Attention, tout cela brûle !' },
      { type: 'cycle', q: 'Fais tourner le cycle de l’eau.', sc: { t: 'soleil', s: 'ete' } },
      { type: 'ordre', q: 'Remets les quatre étapes du cycle de l’eau dans l’ordre, en commençant par la mer.', sc: { t: 'soleil', s: 'ete' }, options: ['Précipitations', 'Évaporation', 'Ruissellement', 'Condensation'], ordre: ['Évaporation', 'Condensation', 'Précipitations', 'Ruissellement'],
        aides: { 'Évaporation': 'Tout commence quand le Soleil chauffe la mer : l’eau s’évapore.', 'Condensation': 'Une fois en l’air, la vapeur refroidit et forme un nuage : c’est la condensation.',
          'Précipitations': 'Quand le nuage est formé, la pluie tombe : ce sont les précipitations.', 'Ruissellement': 'À la fin, l’eau de pluie coule jusqu’à la mer : c’est le ruissellement.' },
        savoir: 'Évaporation, condensation, précipitations, ruissellement… puis tout recommence. C’est toujours la même eau qui voyage !' },
      { type: 'choix', q: 'La vapeur d’eau qui monte de la mer, peut-on la voir ?', sc: { t: 'soleil', s: 'ete' }, options: ['Oui, elle est blanche', 'Non, elle est invisible', 'Oui, elle est bleue'], bon: 'Non, elle est invisible',
        aide: 'Ce qu’on voit au-dessus d’une casserole, ce sont déjà de minuscules gouttes. La vapeur d’eau, elle, est un gaz transparent.', savoir: 'La vapeur d’eau est un gaz invisible. Il y en a toujours un peu dans l’air.' },
      { type: 'choix', q: 'De quoi est fait un nuage ?', sc: { t: 'nuages', s: 'ete' }, options: ['De fumée', 'De coton très léger', 'De minuscules gouttes d’eau ou de cristaux de glace'], bon: 'De minuscules gouttes d’eau ou de cristaux de glace',
        aide: 'Souviens-toi : en refroidissant, la vapeur d’eau redevient liquide.', savoir: 'Un nuage, ce sont des milliards de gouttelettes ou de cristaux de glace, si petits qu’ils flottent dans l’air.' },
      { type: 'choix', q: 'L’eau de la rivière arrive dans la mer. Et ensuite ?', sc: { t: 'soleil', s: 'ete' }, options: ['Elle disparaît pour toujours', 'Le Soleil la chauffe et le cycle recommence', 'Elle reste au fond de la mer'], bon: 'Le Soleil la chauffe et le cycle recommence',
        aide: 'Un cycle, c’est une boucle : on revient toujours au point de départ.', savoir: 'Le cycle de l’eau ne s’arrête jamais. L’eau que tu bois a peut-être déjà été un nuage !' }
    ] },
    { id: 'nuages', titre: 'Les nuages', icone: 'cumulus', permute: [[1, 2, 3, 4], [5, 6]], manches: [
      { type: 'info', q: 'Voici quatre nuages à connaître. Observe bien leur forme et leur hauteur, puis continue.', tab: { k: 'album' }, sc: { t: 'soleil' } },
      { type: 'choix', q: 'Blanc et bien rond comme une boule de coton. Quel est ce nuage ?', tab: { k: 'nuage', n: 'cumulus' }, sc: { t: 'soleil' }, options: NUAGES, texte: 1, bon: 'cumulus',
        aide: 'Le nuage de beau temps, rond comme du coton, à la base bien plate : c’est le cumulus.', savoir: 'Le cumulus : un nuage de beau temps, bas dans le ciel.' },
      { type: 'choix', q: 'De fins cheveux blancs, très haut dans le ciel. Quel est ce nuage ?', tab: { k: 'nuage', n: 'cirrus' }, sc: { t: 'soleil' }, options: NUAGES, texte: 1, bon: 'cirrus',
        aide: 'Les filaments blancs tout en haut du ciel, comme des cheveux : ce sont les cirrus.', savoir: 'Le cirrus flotte très haut, à plus de 6 km. Là-haut il fait si froid qu’il est fait de cristaux de glace.' },
      { type: 'choix', q: 'Un nuage énorme, sombre, haut comme une montagne. Quel est ce nuage ?', tab: { k: 'nuage', n: 'cumulonimbus' }, sc: { t: 'nuages' }, options: NUAGES, texte: 1, bon: 'cumulonimbus',
        aide: 'Le géant sombre au sommet aplati, c’est le cumulonimbus.', savoir: 'Le cumulonimbus est le nuage d’orage : éclairs, tonnerre, grosses averses et parfois grêle.' },
      { type: 'choix', q: 'Un voile gris et plat qui couvre tout le ciel. Quel est ce nuage ?', tab: { k: 'nuage', n: 'stratus' }, sc: { t: 'nuages' }, options: NUAGES, texte: 1, bon: 'stratus',
        aide: 'La couche grise et uniforme, très basse : c’est le stratus.', savoir: 'Le stratus : une couche grise et basse. Il donne un temps gris et parfois de la bruine, une pluie très fine.' },
      { type: 'choix', genre: 'nuage', q: 'Lequel de ces nuages apporte l’orage ?', sc: { t: 'nuages' }, options: ['cirrus', 'cumulonimbus', 'cumulus', 'stratus'], bon: 'cumulonimbus',
        aide: 'Le nuage d’orage est le plus gros de tous : sombre, immense, avec un sommet aplati.', ap: { t: 'orage' }, savoir: 'Le cumulonimbus ! Quand il arrive, on rentre se mettre à l’abri.' },
      { type: 'choix', genre: 'nuage', q: 'Lequel reste tout entier très haut dans le ciel, là où l’eau est en glace ?', sc: { t: 'soleil' }, options: ['stratus', 'cumulus', 'cirrus', 'cumulonimbus'], bon: 'cirrus',
        aide: 'Le cumulonimbus monte très haut, mais il commence bas. Cherche les fins filaments blancs, tout en haut du ciel.', savoir: 'Le cirrus. Ses cristaux de glace dessinent de fins cheveux blancs.' }
    ] },
    { id: 'saisons', titre: 'Pourquoi des saisons ?', icone: 'terre', manches: [
      { type: 'info', q: 'La Terre fait le tour du Soleil en un an. Elle est penchée, et toujours du même côté. Touche chaque Terre pour voir la saison en France (le point rouge), puis continue.', tab: { k: 'orbite', libre: 1 }, sc: { t: 'soleil' } },
      { type: 'orbite', q: 'Touche la Terre quand c’est l’été en France : la moitié nord, celle du point rouge, penche vers le Soleil.', tab: { k: 'orbite' }, sc: { t: 'soleil', s: 'ete' }, bon: 'ete',
        aide: 'Regarde le haut de chaque Terre, là où se trouve le point rouge : sur laquelle penche-t-il vers le Soleil ?', savoir: 'En été, le nord de la Terre penche vers le Soleil : le Soleil monte haut dans le ciel et les jours sont longs.' },
      { type: 'orbite', q: 'Et maintenant, touche la Terre quand c’est l’hiver en France.', tab: { k: 'orbite' }, sc: { t: 'nuages', s: 'hiver' }, bon: 'hiver',
        aide: 'En hiver, c’est le contraire de l’été : le nord de la Terre penche à l’opposé du Soleil.', savoir: 'En hiver, le nord penche à l’opposé du Soleil : le Soleil reste bas dans le ciel et les jours sont courts.' },
      { type: 'choix', q: 'Pourquoi fait-il plus chaud en été ?', tab: { k: 'orbite', montre: 1 }, sc: { t: 'soleil', s: 'ete' }, options: ['La Terre est plus près du Soleil', 'Le Soleil monte plus haut dans le ciel et les jours sont plus longs', 'Le Soleil brille plus fort'], bon: 'Le Soleil monte plus haut dans le ciel et les jours sont plus longs',
        aides: { 'La Terre est plus près du Soleil': 'Eh non ! Début janvier, en plein hiver chez nous, la Terre est même au plus près du Soleil.', 'Le Soleil brille plus fort': 'Le Soleil brille pareil toute l’année. C’est la Terre penchée qui change tout.' },
        savoir: 'Parce que la Terre est penchée : en été, les rayons du Soleil arrivent plus droit sur nous, et plus longtemps chaque jour.' },
      { type: 'choix', tab: { k: 'orbite', montre: 1 }, savoir: 'Les saisons sont inversées entre le nord et le sud : en Australie, Noël tombe en été !', var: [
        { q: 'Quand c’est l’été en France, quelle saison est-ce en Australie, dans la moitié sud de la Terre ?', sc: { t: 'soleil', s: 'ete' }, options: ['L’été aussi', 'L’hiver', 'Le printemps'], bon: 'L’hiver', aide: 'Quand le nord penche vers le Soleil, le sud penche de l’autre côté.' },
        { q: 'Quand c’est l’hiver en France, quelle saison est-ce en Australie, dans la moitié sud de la Terre ?', sc: { t: 'nuages', s: 'hiver' }, options: ['L’hiver aussi', 'L’été', 'L’automne'], bon: 'L’été', aide: 'Quand le nord penche à l’opposé du Soleil, c’est le sud qui penche vers lui.' }] },
      { type: 'orbite', tab: { k: 'orbite' }, savoir: 'Printemps, été, automne, hiver : un tour complet autour du Soleil, c’est une année.', var: [
        { q: 'La Terre avance en suivant les flèches. Touche la Terre quand c’est le printemps en France.', sc: { t: 'soleil', s: 'printemps' }, bon: 'printemps', aide: 'Trouve d’abord l’hiver, là où le nord penche à l’opposé du Soleil. Puis suis les flèches : la saison suivante est le printemps.' },
        { q: 'La Terre avance en suivant les flèches. Touche la Terre quand c’est l’automne en France.', sc: { t: 'soleil', s: 'automne' }, bon: 'automne', aide: 'Trouve d’abord l’été, là où le nord penche vers le Soleil. Puis suis les flèches : la saison suivante est l’automne.' }] },
      { type: 'choix', q: 'Combien de temps la Terre met-elle pour faire un tour complet autour du Soleil ?', tab: { k: 'orbite', montre: 1 }, sc: { t: 'soleil' }, options: ['Un jour', 'Un mois', 'Un an'], bon: 'Un an',
        aides: { 'Un jour': 'En un jour, la Terre fait un tour sur elle-même : c’est ce qui donne le jour et la nuit.', 'Un mois': 'Un mois, c’est à peu près le temps que met la Lune pour tourner autour de la Terre.' },
        savoir: 'Un an : 365 jours et un quart, le temps de voir passer les quatre saisons.' }
    ] },
    { id: 'bulletin', titre: 'Le bulletin météo', icone: 'carte', manches: [
      { type: 'carte', sc: { t: 'nuages' }, palette: ['soleil', 'pluie', 'neige'], savoir: 'Sur une carte, le nord est en haut et le sud en bas.',
        var: [carte2('pluie', 'soleil'), carte2('soleil', 'pluie'), carte2('neige', 'soleil'), carte2('soleil', 'neige')] },
      { type: 'carte', sc: { t: 'vent' }, palette: T5, savoir: 'Sur une carte : nord en haut, sud en bas, est à droite, ouest à gauche.',
        var: [carte4('orage', 'vent', 'soleil', 'pluie'), carte4('pluie', 'soleil', 'vent', 'neige'), carte4('vent', 'orage', 'pluie', 'soleil'), carte4('soleil', 'pluie', 'orage', 'vent')] },
      { type: 'carte', sc: { t: 'nuages', s: 'hiver' }, palette: T5, savoir: 'Quand il fait bien moins de 0 °C, les nuages donnent de la neige, pas de la pluie.',
        var: [enigme(4, 'sud', 'ouest', 'est'), enigme(6, 'est', 'sud', 'nord'), enigme(2, 'ouest', 'nord', 'sud'), enigme(3, 'nord', 'est', 'ouest')] },
      { type: 'choix', sc: { t: 'vent' }, savoir: 'Les météorologues regardent d’où vient le vent pour prévoir où iront les nuages.', var: [pousse('ouest', 'est'), pousse('est', 'ouest')] },
      { type: 'carte', libre: 1, q: 'À toi ! Invente la météo de demain : pose un pictogramme au nord, au sud, à l’est et à l’ouest de l’île, puis passe à l’antenne.', sc: { t: 'soleil' }, palette: T5 }
    ] },
    { id: 'alerte', titre: 'Alerte orage', icone: 'orage', manches: [
      { type: 'choix', q: 'Compte les secondes entre l’éclair et le tonnerre. Le son met environ 3 secondes pour parcourir 1 km. À quelle distance est l’orage ?', sc: { t: 'orage' }, var: [tonnerre(6, [1, 6]), tonnerre(9, [1, 9])] },
      { type: 'choix', q: 'Nouvel éclair ! Compte encore. À quelle distance est l’orage maintenant ?', tab: { k: 'compte', sec: 3 }, sc: { t: 'orage' }, options: ['1 km', '3 km', '9 km'], bon: '1 km',
        aide: 'Cette fois, 3 secondes seulement. Le son fait 1 km en 3 secondes.', savoir: '3 secondes : 1 km. L’orage est tout près ! Il fallait déjà être à l’abri au premier coup de tonnerre.' },
      { type: 'choix', q: 'Pourquoi voit-on l’éclair avant d’entendre le tonnerre ?', sc: { t: 'orage' }, options: ['Le tonnerre part plus tard', 'La lumière va beaucoup plus vite que le son', 'Nos yeux sont plus près que nos oreilles'], bon: 'La lumière va beaucoup plus vite que le son',
        aide: 'L’éclair et le tonnerre partent en même temps. Mais l’un des deux voyage bien plus vite que l’autre…', savoir: 'La lumière arrive presque tout de suite. Le son, lui, avance à environ 340 mètres par seconde.' },
      { type: 'choix', q: 'L’orage arrive. Où se mettre à l’abri ?', sc: { t: 'orage' }, options: ['Sous un grand arbre', 'Au sommet de la colline', 'Dans une maison ou une voiture fermée'], bon: 'Dans une maison ou une voiture fermée',
        aides: { 'Sous un grand arbre': 'Surtout pas ! La foudre frappe souvent ce qui est haut et isolé, comme un arbre.', 'Au sommet de la colline': 'Surtout pas ! Tout en haut, on est le point le plus élevé : c’est là que la foudre risque de tomber.' },
        savoir: 'Une maison ou une voiture fermée protègent de la foudre. On s’éloigne des arbres, des sommets et de l’eau.' },
      { type: 'choix', genre: 'nuage', q: 'Quel nuage fabrique les orages ?', sc: { t: 'orage' }, options: ['cumulus', 'stratus', 'cumulonimbus', 'cirrus'], bon: 'cumulonimbus',
        aide: 'C’est le géant sombre, haut comme une montagne, au sommet aplati.', savoir: 'Le cumulonimbus peut monter à plus de 10 km de haut !' },
      { type: 'choix', q: 'L’orage s’éloigne et le Soleil revient alors qu’il pleut encore. Pour voir l’arc-en-ciel, où doit se trouver le Soleil ?', sc: { t: 'pluie', arc: 1 }, options: ['En face de moi', 'Dans mon dos', 'Juste au-dessus de ma tête'], bon: 'Dans mon dos',
        aide: 'La lumière du Soleil doit entrer dans les gouttes de pluie, puis revenir vers tes yeux.', savoir: 'L’arc-en-ciel apparaît toujours à l’opposé du Soleil : sa lumière entre dans les gouttes, s’y reflète et ressort séparée en couleurs.' },
      { type: 'choix', q: 'Dernier relevé : lis le thermomètre. De gros nuages gris arrivent. Que va-t-il tomber ?', options: ['De la pluie', 'De la neige', 'Rien du tout'], var: [
        { tab: { k: 'thermo', v: -2 }, sc: { t: 'nuages', s: 'hiver', gel: 1 }, bon: 'De la neige', aide: 'Lis le thermomètre : il fait −2 °C, moins que 0 °C. À cette température, l’eau gèle.', ap: { t: 'neige' }, savoir: 'À −2 °C, sous zéro, il neige. Bravo : tu sais lire le ciel et les instruments comme les météorologues !' },
        { tab: { k: 'thermo', v: -4 }, sc: { t: 'nuages', s: 'hiver', gel: 1 }, bon: 'De la neige', aide: 'Lis le thermomètre : il fait −4 °C, moins que 0 °C. À cette température, l’eau gèle.', ap: { t: 'neige' }, savoir: 'À −4 °C, sous zéro, il neige. Bravo : tu sais lire le ciel et les instruments comme les météorologues !' },
        { tab: { k: 'thermo', v: 6 }, sc: { t: 'nuages', s: 'automne' }, bon: 'De la pluie', aide: 'Lis le thermomètre : il fait 6 °C, plus que 0 °C. À cette température, l’eau ne gèle pas.', ap: { t: 'pluie' }, savoir: 'À 6 °C, au-dessus de zéro, il pleut. Bravo : tu sais lire le ciel et les instruments comme les météorologues !' }] }
    ] }
  ];

  // Le cycle de l'eau, étape par étape : ce qu'on demande, l'aide si on touche autre chose, ce qu'on retient.
  var CYCLE = [
    { geste: 'chauffe', etiq: [40, 470], cible: 'soleil', n: 3, q: 'Qu’est-ce qui chauffe la mer ? Touche-le trois fois pour chauffer l’eau.', aide: 'C’est le Soleil qui chauffe la mer. Touche le Soleil.',
      nom: 'Évaporation', savoir: 'L’eau chauffée par le Soleil se change en vapeur d’eau, un gaz invisible qui monte dans l’air. (Ici, on l’a dessinée pour la suivre.)' },
    { geste: 'refroidit', etiq: [262, 338], cible: 'vapeur', n: 3, q: 'La vapeur monte. Là-haut, l’air est froid : touche chaque bouffée de vapeur pour la refroidir.', aide: 'Touche les bouffées de vapeur qui montent au-dessus de la mer.',
      nom: 'Condensation', savoir: 'En refroidissant, la vapeur redevient de minuscules gouttes d’eau. Ensemble, elles forment un nuage.' },
    { geste: 'pousse', cible: 'nuage', n: 3, q: 'Le vent pousse le nuage vers la montagne. Touche le nuage pour souffler dessus.', aide: 'Touche le nuage pour le pousser vers la montagne.',
      nom: 'Le voyage du nuage', savoir: 'Le vent emporte le nuage. Au-dessus de la montagne, l’air est encore plus froid : les gouttelettes se rassemblent et grossissent.' },
    { geste: 'pleut', etiq: [700, 268], cible: 'nuage', n: 1, q: 'Les gouttes sont devenues trop lourdes pour flotter. Touche le nuage pour le faire pleuvoir.', aide: 'Touche le gros nuage gris au-dessus de la montagne.',
      nom: 'Précipitations', savoir: 'L’eau retombe : en pluie, ou en neige quand il fait très froid, comme au sommet de la montagne.' },
    { geste: 'bouees', etiq: [640, 668], cible: 'bouee', n: 4, q: 'Suis l’eau de pluie jusqu’à la mer : touche les bouées de la rivière, de la plus haute à la plus basse.', aide: 'L’eau coule toujours vers le bas. Commence par la bouée la plus haute, près de la montagne, puis descends.',
      nom: 'Ruissellement', savoir: 'L’eau descend par les ruisseaux et les rivières jusqu’à la mer. Une partie s’infiltre aussi dans le sol. Et le cycle recommence !' }
  ];

  // La même histoire pour les petits : trois gestes, pas de mots savants. La vapeur se change toute seule en nuage, et la rivière grossit sous la pluie.
  var CYCLE4 = [
    { geste: 'chauffe', auto: 1, ic: 'soleil', cible: 'soleil', n: 3, q: 'Fabrique la pluie ! Touche le soleil trois fois pour chauffer la mer.', aide: 'C’est le soleil qui chauffe la mer. Touche le soleil, tout en haut.',
      savoir: 'Le soleil chauffe la mer. L’eau monte dans le ciel et fait un nuage.' },
    { geste: 'pousse', ic: 'vent', cible: 'nuage', n: 3, q: 'Touche le nuage trois fois : le vent le pousse vers la montagne.', aide: 'Touche le nuage blanc, dans le ciel.',
      savoir: 'Le vent emporte le nuage. Il est devenu gros et gris : il est plein de gouttes d’eau.' },
    { geste: 'pleut', ic: 'pluie', cible: 'nuage', n: 1, q: 'Touche le gros nuage gris pour faire tomber la pluie !', aide: 'Touche le gros nuage gris, au-dessus de la montagne.',
      savoir: 'Il pleut ! L’eau coule dans la rivière et retourne à la mer. Et tout recommence !' }
  ];
  // Les sept couleurs de l'arc-en-ciel, du haut vers le bas : [nom, avec l'article, teinte].
  var ARC = [['rouge', 'le rouge', '#e8443a'], ['orange', 'l’orange', '#ff8a2a'], ['jaune', 'le jaune', '#ffd23c'], ['vert', 'le vert', '#4fc26a'], ['bleu', 'le bleu', '#3aa7e8'], ['indigo', 'l’indigo', '#4f5fd0'], ['violet', 'le violet', '#9a55c9']];

  var M = { 4: quatre, 7: sept, OPT: OPT, AIDE_TEMPS: AIDE_TEMPS, CYCLE: CYCLE, CYCLE4: CYCLE4, ARC: ARC, JOURS: JOURS, DU: DU, LA: { nord: 'au nord', ouest: 'à l’ouest', est: 'à l’est', sud: 'au sud', centre: 'au centre, sur la montagne' } };
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.METEO = M;
})(this);
