// La station météo : les missions des deux âges. Rien que des données ; jeu.js les joue, verifier.js les relit.
// Une manche = { type, q (la consigne), sc (le paysage avant), ap (le paysage après la bonne réponse), savoir (ce qu'on retient) }.
//   choix  : une seule bonne réponse parmi « options » (bon)            multi : toutes les bonnes à trouver (bons)
//   regle  : régler le thermomètre sur « cible »                         ordre : toucher les étiquettes dans l'ordre
//   orbite : toucher la bonne Terre autour du Soleil                     carte : poser les pictogrammes du bulletin
//   cycle  : le cycle de l'eau à faire tourner dans le paysage           info  : observer, puis continuer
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
    { id: 'soleil-pluie', titre: 'Soleil et pluie', icone: 'soleil', manches: [
      { type: 'choix', q: 'Fais briller le soleil !', sc: { t: 'nuages' }, options: T2, bon: 'soleil', aides: AIDE_TEMPS, ap: { t: 'soleil' }, savoir: 'Le soleil brille. Il nous donne la lumière et la chaleur.' },
      { type: 'choix', q: 'Fais tomber la pluie !', sc: { t: 'nuages' }, options: T2, bon: 'pluie', aides: AIDE_TEMPS, ap: { t: 'pluie' }, savoir: 'Il pleut ! La pluie tombe des nuages.' },
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', sc: { t: 'soleil' }, options: T2, bon: 'soleil', aides: AIDE_TEMPS, savoir: 'Oui ! Il fait soleil.' },
      { type: 'choix', q: 'Et maintenant, quel temps fait-il ?', sc: { t: 'pluie' }, options: T2, bon: 'pluie', aides: AIDE_TEMPS, savoir: 'Oui ! Il pleut.' }
    ] },
    { id: 'neige-vent', titre: 'Neige et vent', icone: 'neige', manches: [
      { type: 'choix', q: 'Fais tomber la neige !', sc: { t: 'nuages', s: 'hiver' }, options: T4, bon: 'neige', aides: AIDE_TEMPS, ap: { t: 'neige' }, savoir: 'Il neige ! La neige tombe quand il fait très froid.' },
      { type: 'choix', q: 'Fais souffler le vent !', sc: { t: 'nuages', s: 'automne' }, options: T4, bon: 'vent', aides: AIDE_TEMPS, ap: { t: 'vent' }, savoir: 'Le vent souffle ! Le vent, c’est de l’air qui bouge.' },
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', sc: { t: 'neige', s: 'hiver' }, options: T4, bon: 'neige', aides: AIDE_TEMPS, savoir: 'Oui ! Il neige. Tout devient blanc.' },
      { type: 'choix', q: 'Et maintenant, quel temps fait-il ?', sc: { t: 'vent', s: 'automne' }, options: T4, bon: 'vent', aides: AIDE_TEMPS, savoir: 'Oui ! Il y a du vent. Les feuilles s’envolent.' }
    ] },
    { id: 'habille', titre: 'Habille Lou', icone: 'bonnet', manches: [
      { type: 'multi', genre: 'habit', q: 'Il fait grand soleil. Habille Lou !', sc: { t: 'soleil', vue: 'lou' }, options: ['chapeau', 'bonnet', 'lunettes', 'bottes'], bons: ['chapeau', 'lunettes'],
        aides: { bonnet: 'Le bonnet tient chaud. Au soleil, Lou aurait trop chaud !', bottes: 'Les bottes, c’est pour la pluie.' }, savoir: 'Un chapeau et des lunettes : Lou est bien protégé du soleil.' },
      { type: 'multi', genre: 'habit', q: 'Il pleut. Habille Lou !', sc: { t: 'pluie', vue: 'lou' }, options: ['cire', 'chapeau', 'bottes', 'maillot'], bons: ['cire', 'bottes'],
        aides: { chapeau: 'Le chapeau de soleil serait tout mouillé !', maillot: 'Le maillot de bain, c’est pour se baigner quand il fait chaud.' }, savoir: 'Avec l’imperméable et les bottes, Lou reste au sec.' },
      { type: 'multi', genre: 'habit', q: 'Il neige. Habille Lou !', sc: { t: 'neige', s: 'hiver', vue: 'lou' }, options: ['bonnet', 'maillot', 'moufles', 'manteau'], bons: ['bonnet', 'moufles', 'manteau'],
        aides: { maillot: 'Brrr ! En maillot de bain dans la neige, Lou aurait trop froid.' }, savoir: 'Bonnet, moufles et gros manteau : Lou a bien chaud.' }
    ] },
    { id: 'orage', titre: 'L’orage', icone: 'orage', manches: [
      { type: 'choix', q: 'Fais gronder l’orage !', sc: { t: 'nuages' }, options: T5, bon: 'orage', aides: AIDE_TEMPS, ap: { t: 'orage' }, savoir: 'C’est l’orage ! On voit l’éclair, puis on entend le tonnerre.' },
      { type: 'choix', q: 'Pendant l’orage, où Lou se met-il à l’abri ?', sc: { t: 'orage' }, options: ['arbre', 'maison'], bon: 'maison',
        aides: { arbre: 'Jamais sous un arbre pendant l’orage : la foudre peut tomber dessus.' }, savoir: 'Oui ! Pendant l’orage, on rentre à la maison.' },
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', sc: { t: 'orage' }, options: T5, bon: 'orage', aides: AIDE_TEMPS, savoir: 'Oui ! C’est l’orage.' },
      { type: 'choix', q: 'L’orage est fini. Fais revenir le soleil !', sc: { t: 'pluie' }, options: T5, bon: 'soleil', aides: AIDE_TEMPS, ap: { t: 'soleil' }, savoir: 'Le soleil est revenu !' }
    ] },
    { id: 'arc', titre: 'L’arc-en-ciel', icone: 'arc', manches: [
      { type: 'multi', genre: 'temps', q: 'Pour faire un arc-en-ciel, il faut deux choses. Trouve-les !', sc: { t: 'nuages' }, options: ['soleil', 'neige', 'pluie'], bons: ['soleil', 'pluie'],
        aides: { neige: 'Pas la neige. Il faut des gouttes d’eau, et de la lumière.' }, ap: { t: 'pluie', arc: 1 }, savoir: 'Le soleil éclaire les gouttes de pluie : voilà l’arc-en-ciel !' },
      { type: 'choix', genre: 'couleur', q: 'Quelle couleur est tout en haut de l’arc-en-ciel ?', sc: { t: 'pluie', arc: 1 }, options: ['vert', 'rouge', 'violet'], bon: 'rouge',
        aide: 'Regarde bien l’arc-en-ciel : quelle couleur est tout en haut ?', savoir: 'Oui ! Le rouge est tout en haut.' },
      { type: 'choix', genre: 'couleur', q: 'Et quelle couleur est tout en bas ?', sc: { t: 'pluie', arc: 1 }, options: ['violet', 'jaune', 'rouge'], bon: 'violet',
        aide: 'Regarde bien l’arc-en-ciel : quelle couleur est tout en bas, à l’intérieur ?', savoir: 'Oui ! Le violet est tout en bas.' },
      { type: 'choix', q: 'Qu’est-ce qu’on voit dans le ciel ?', sc: { t: 'pluie', arc: 1 }, options: ['neige', 'arc', 'orage'], bon: 'arc', aides: AIDE_TEMPS, savoir: 'Un arc-en-ciel ! Il a toutes les couleurs.' }
    ] },
    { id: 'saisons', titre: 'Les quatre saisons', icone: 'automne', manches: [
      { type: 'choix', q: 'Au printemps, l’arbre est en fleurs. Trouve le printemps !', sc: { t: 'soleil', s: 'hiver' }, options: SAISONS, bon: 'printemps', aides: AIDE_SAISON, ap: { s: 'printemps' }, savoir: 'C’est le printemps : les fleurs poussent.' },
      { type: 'choix', q: 'En été, il fait chaud. L’arbre est vert, avec des fruits. Trouve l’été !', sc: { t: 'soleil', s: 'printemps' }, options: SAISONS, bon: 'ete', aides: AIDE_SAISON, ap: { s: 'ete' }, savoir: 'C’est l’été : il fait chaud, les fruits sont mûrs.' },
      { type: 'choix', q: 'En automne, les feuilles deviennent orange et tombent. Trouve l’automne !', sc: { t: 'soleil', s: 'ete' }, options: SAISONS, bon: 'automne', aides: AIDE_SAISON, ap: { s: 'automne', t: 'vent' }, savoir: 'C’est l’automne : les feuilles tombent.' },
      { type: 'choix', q: 'En hiver, l’arbre n’a plus de feuilles. Trouve l’hiver !', sc: { t: 'nuages', s: 'automne' }, options: SAISONS, bon: 'hiver', aides: AIDE_SAISON, ap: { s: 'hiver', t: 'neige' }, savoir: 'C’est l’hiver : il fait froid.' },
      { type: 'choix', q: 'Après l’hiver, quelle saison revient ?', sc: { t: 'soleil', s: 'hiver' }, options: SAISONS, bon: 'printemps', aide: 'Après l’hiver, les fleurs reviennent. Cherche l’arbre en fleurs.', ap: { s: 'printemps' }, savoir: 'Oui ! Après l’hiver revient le printemps.' }
    ] },
    { id: 'valise', titre: 'La valise de Lou', icone: 'parapluie', manches: [
      { type: 'multi', genre: 'habit', q: 'C’est l’hiver, il neige. Trouve tout ce qui tient chaud !', sc: { t: 'neige', s: 'hiver', vue: 'lou' }, options: ['bonnet', 'maillot', 'moufles', 'chapeau', 'manteau', 'echarpe'], bons: ['bonnet', 'moufles', 'manteau', 'echarpe'],
        aides: { maillot: 'Brrr ! Le maillot de bain, ce n’est pas pour la neige.', chapeau: 'Le chapeau de soleil ne tient pas chaud. Il faut un bonnet.' }, savoir: 'Lou est prêt pour la neige !' },
      { type: 'multi', genre: 'habit', q: 'C’est l’été, grand soleil. Lou va à la plage !', sc: { t: 'soleil', s: 'ete', vue: 'lou' }, options: ['manteau', 'chapeau', 'bottes', 'lunettes', 'bonnet', 'maillot'], bons: ['chapeau', 'lunettes', 'maillot'],
        aides: { manteau: 'Avec un gros manteau en été, Lou aurait bien trop chaud !', bottes: 'Les bottes, c’est pour la pluie.', bonnet: 'Le bonnet, c’est pour l’hiver.' }, savoir: 'Lou est prêt pour la plage !' },
      { type: 'multi', genre: 'habit', q: 'C’est l’automne, il pleut. Lou veut rester au sec !', sc: { t: 'pluie', s: 'automne', vue: 'lou' }, options: ['lunettes', 'cire', 'maillot', 'bottes', 'chapeau', 'parapluie'], bons: ['cire', 'bottes', 'parapluie'],
        aides: { lunettes: 'Pas besoin de lunettes de soleil : le soleil est caché.', maillot: 'Le maillot de bain, c’est pour la plage.', chapeau: 'Le chapeau de soleil serait tout mouillé !' }, savoir: 'Lou peut sauter dans les flaques !' }
    ] },
    { id: 'chef', titre: 'Chef de la station', icone: 'etoile', manches: [
      { type: 'choix', q: 'Regarde dehors. Quel temps fait-il ?', sc: { t: 'vent', s: 'automne' }, options: T5, bon: 'vent', aides: AIDE_TEMPS, savoir: 'Oui ! Le vent souffle fort.' },
      { type: 'choix', q: 'Il fait très froid et le ciel est gris. Que va-t-il tomber ?', sc: { t: 'nuages', s: 'hiver' }, options: ['soleil', 'neige', 'arc'], bon: 'neige',
        aide: 'Quand il fait très froid, ce sont des flocons blancs qui tombent.', ap: { t: 'neige' }, savoir: 'Oui ! Quand il fait très froid, il neige.' },
      { type: 'choix', q: 'Regarde l’arbre. C’est quelle saison ?', sc: { t: 'soleil', s: 'automne' }, options: SAISONS, bon: 'automne', aides: AIDE_SAISON, savoir: 'Oui ! Les feuilles sont orange : c’est l’automne.' },
      { type: 'multi', genre: 'temps', q: 'Fabrique un arc-en-ciel !', sc: { t: 'nuages' }, options: T5, bons: ['soleil', 'pluie'],
        aide: 'Pour l’arc-en-ciel, il faut des gouttes de pluie et la lumière du soleil.', ap: { t: 'pluie', arc: 1 }, savoir: 'Du soleil et de la pluie : voilà l’arc-en-ciel !' },
      { type: 'multi', genre: 'habit', q: 'Il pleut. Habille Lou !', sc: { t: 'pluie', vue: 'lou' }, options: ['bonnet', 'bottes', 'lunettes', 'cire', 'parapluie', 'maillot'], bons: ['bottes', 'cire', 'parapluie'],
        aides: { bonnet: 'Le bonnet, c’est pour quand il fait très froid.', lunettes: 'Pas besoin de lunettes de soleil : le soleil est caché.', maillot: 'Le maillot de bain, c’est pour la plage.' }, savoir: 'Bravo, chef ! Tu connais tous les temps.' }
    ] }
  ];

  /* ───────────────────────────── 7 ans ───────────────────────────── */
  var LIRE = 'Regarde où s’arrête le liquide rouge, puis lis le nombre en face. Chaque petit trait vaut 1 degré.';
  var sept = [
    { id: 'thermo', titre: 'Le thermomètre', icone: 'thermo', manches: [
      { type: 'choix', q: 'Lis le thermomètre. Quelle température fait-il ?', tab: { k: 'thermo', v: 20 }, sc: { t: 'soleil', s: 'printemps' }, options: ['10 °C', '20 °C', '30 °C'], bon: '20 °C', aide: LIRE,
        savoir: '20 °C : une douce journée. Le thermomètre mesure la température en degrés Celsius (°C).' },
      { type: 'choix', q: 'La nuit est tombée. Quelle température fait-il ?', tab: { k: 'thermo', v: -5 }, sc: { t: 'nuages', s: 'hiver' }, options: ['5 °C', '−5 °C', '−15 °C'], bon: '−5 °C',
        aide: 'Le liquide s’arrête sous le zéro : la température est négative. On dit « moins ».', ap: { gel: 1 }, savoir: '−5 °C, « moins cinq » : il fait plus froid que zéro. Il gèle.' },
      { type: 'regle', q: 'Règle le thermomètre sur la température où l’eau se change en glace.', tab: { k: 'thermo', v: 12 }, sc: { t: 'nuages', s: 'hiver' }, cible: 0,
        aide: 'L’eau gèle à 0 °C. Amène le liquide rouge juste en face du 0.', ap: { gel: 1 }, savoir: 'À 0 °C, l’eau gèle : la flaque devient de la glace.' },
      { type: 'choix', q: 'C’est l’été. Lis bien les petits traits : quelle température fait-il ?', tab: { k: 'thermo', v: 27 }, sc: { t: 'soleil', s: 'ete' }, options: ['23 °C', '27 °C', '32 °C'], bon: '27 °C',
        aide: 'Pars du 20 et compte les petits traits jusqu’en haut du liquide : il y en a 7.', savoir: '27 °C : il fait chaud, on cherche l’ombre.' },
      { type: 'choix', q: 'Ce matin, il faisait 4 °C (le repère bleu). Regarde maintenant. De combien de degrés la température a-t-elle monté ?', tab: { k: 'thermo', v: 15, repere: 4 }, sc: { t: 'soleil', s: 'automne' },
        options: ['9 degrés', '11 degrés', '19 degrés'], bon: '11 degrés', aide: 'Il fait maintenant 15 °C. De 4 à 15, compte : 15 − 4.', savoir: 'De 4 °C à 15 °C, la température a monté de 11 degrés. Il fait souvent plus chaud l’après-midi que le matin.' },
      { type: 'regle', q: 'Ce soir, il fait 5 °C. Pendant la nuit, la température baisse de 8 degrés. Règle le thermomètre sur la température de la nuit.', tab: { k: 'thermo', v: 5 }, sc: { t: 'nuages', s: 'hiver' }, cible: -3,
        aide: 'Descends de 5 degrés pour arriver à 0, puis encore de 3 degrés sous zéro.', ap: { gel: 1, t: 'neige' }, savoir: '5 − 8 = −3. À −3 °C, il gèle : s’il tombe quelque chose, ce sera de la neige.' }
    ] },
    { id: 'girouette', titre: 'La girouette', icone: 'girouette', manches: [
      { type: 'choix', q: 'La flèche de la girouette montre d’où vient le vent. D’où vient-il ?', tab: { k: 'girouette', dir: 0 }, sc: { t: 'vent' }, options: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], bon: 'du nord',
        aide: 'Regarde la pointe de la flèche : elle est tournée vers le N, le nord.', savoir: 'Un vent du nord vient du nord. On nomme toujours le vent par l’endroit d’où il vient.' },
      { type: 'choix', q: 'Le vent a tourné. D’où vient-il maintenant ?', tab: { k: 'girouette', dir: 270 }, sc: { t: 'vent' }, options: ['du nord', 'de l’est', 'du sud', 'de l’ouest'], bon: 'de l’ouest',
        aide: 'La pointe de la flèche montre le O : c’est l’ouest, à gauche sur la rose des vents.', savoir: 'En France, le vent d’ouest arrive de l’océan Atlantique : il apporte souvent des nuages et de la pluie.' },
      { type: 'choix', q: 'La flèche s’arrête entre deux lettres. D’où vient le vent ?', tab: { k: 'girouette', dir: 135 }, sc: { t: 'vent' }, options: ['du nord-est', 'du sud-est', 'du sud-ouest'], bon: 'du sud-est',
        aide: 'La pointe est entre le S (sud) et le E (est) : on colle les deux mots.', savoir: 'Entre le sud et l’est, c’est le sud-est.' },
      { type: 'choix', q: 'Le vent vient de l’ouest. Vers où pousse-t-il les nuages ?', tab: { k: 'girouette', dir: 270, nuages: 1 }, sc: { t: 'vent' }, options: ['vers l’ouest', 'vers le nord', 'vers l’est'], bon: 'vers l’est',
        aide: 'Le vent part de l’ouest et traverse tout le ciel : il emporte les nuages de l’autre côté.', savoir: 'Le vent d’ouest pousse les nuages vers l’est : ils vont à l’opposé de la pointe de la flèche.' },
      { type: 'choix', q: 'En France, le vent du nord arrive des régions polaires. Quand il souffle, que fait la température ?', tab: { k: 'girouette', dir: 0 }, sc: { t: 'vent', s: 'hiver' }, options: ['Elle monte', 'Elle baisse', 'Elle ne change pas'], bon: 'Elle baisse',
        aide: 'Près du pôle Nord, l’air est glacé. Le vent du nord apporte cet air froid jusqu’à nous.', savoir: 'Le vent du nord apporte de l’air froid : la température baisse.' },
      { type: 'choix', q: 'À côté de la girouette, les petites coupelles de l’anémomètre tournent très vite. Qu’est-ce que cela veut dire ?', tab: { k: 'girouette', dir: 225 }, sc: { t: 'vent' }, options: ['Il va faire chaud', 'Le vent souffle fort', 'Il va pleuvoir'], bon: 'Le vent souffle fort',
        aide: 'C’est le vent qui pousse les coupelles. Plus il souffle fort, plus elles tournent vite.', savoir: 'L’anémomètre mesure la vitesse du vent. La girouette, elle, montre d’où il vient.' }
    ] },
    { id: 'pluvio', titre: 'Le pluviomètre', icone: 'pluvio', manches: [
      { type: 'choix', q: 'Le pluviomètre recueille la pluie. Combien de millimètres d’eau est-il tombé ?', tab: { k: 'pluvio', mm: 10 }, sc: { t: 'pluie' }, options: ['5 mm', '10 mm', '20 mm'], bon: '10 mm',
        aide: 'Regarde la surface de l’eau, puis lis le nombre en face.', savoir: '10 mm. On mesure la hauteur de pluie en millimètres (mm).' },
      { type: 'choix', q: 'Grosse averse ! Combien de millimètres cette fois ?', tab: { k: 'pluvio', mm: 35 }, sc: { t: 'pluie' }, options: ['30 mm', '35 mm', '40 mm'], bon: '35 mm',
        aide: 'L’eau s’arrête entre 30 et 40, sur le trait du milieu.', savoir: '35 mm : juste entre 30 et 40.' },
      { type: 'choix', q: 'On a vidé le pluviomètre chaque soir. Quel jour a-t-il plu le plus ?', tab: { k: 'jours', jours: [['lundi', 5], ['mardi', 20], ['mercredi', 10]] }, sc: { t: 'nuages' }, options: ['lundi', 'mardi', 'mercredi'], bon: 'mardi',
        aide: 'Cherche le pluviomètre où l’eau monte le plus haut.', savoir: 'Mardi : 20 mm. Plus l’eau monte haut, plus il a plu.' },
      { type: 'choix', q: 'Combien de pluie est-il tombé en tout pendant ces trois jours ?', tab: { k: 'jours', jours: [['lundi', 5], ['mardi', 20], ['mercredi', 10]] }, sc: { t: 'nuages' }, options: ['25 mm', '35 mm', '45 mm'], bon: '35 mm',
        aide: 'Lis chaque pluviomètre, puis additionne : 5 + 20 + 10.', savoir: '5 + 20 + 10 = 35 mm en trois jours.' },
      { type: 'choix', q: '1 mm de pluie, c’est 1 litre d’eau tombé sur chaque mètre carré de sol. Il est tombé 10 mm. Combien de litres sur 1 mètre carré ?', tab: { k: 'pluvio', mm: 10 }, sc: { t: 'pluie' }, options: ['1 litre', '10 litres', '100 litres'], bon: '10 litres',
        aide: '1 mm donne 1 litre. Alors 10 mm donnent 10 fois plus.', savoir: '10 mm de pluie = 10 litres d’eau sur chaque mètre carré : un grand seau !' },
      { type: 'choix', q: 'Où faut-il installer le pluviomètre pour bien mesurer la pluie ?', tab: { k: 'pluvio', mm: 0 }, sc: { t: 'nuages' }, options: ['Sous un arbre', 'Dehors, loin des arbres et des murs', 'Sous le toit de la station'], bon: 'Dehors, loin des arbres et des murs',
        aide: 'Un arbre, un mur ou un toit arrêtent une partie des gouttes. Le pluviomètre doit recevoir toute la pluie.', savoir: 'En terrain dégagé, rien n’arrête les gouttes : la mesure est juste.' }
    ] },
    { id: 'cycle', titre: 'Le cycle de l’eau', icone: 'cycle', manches: [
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
    { id: 'nuages', titre: 'Les nuages', icone: 'cumulus', manches: [
      { type: 'info', q: 'Voici quatre grandes familles de nuages. Observe bien leur forme et leur hauteur, puis continue.', tab: { k: 'album' }, sc: { t: 'soleil' } },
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
      { type: 'choix', genre: 'nuage', q: 'Lequel flotte le plus haut, là où l’eau est en glace ?', sc: { t: 'soleil' }, options: ['stratus', 'cumulus', 'cirrus', 'cumulonimbus'], bon: 'cirrus',
        aide: 'Cherche les fins filaments blancs : ils sont tout en haut du ciel.', savoir: 'Le cirrus. Ses cristaux de glace dessinent de fins cheveux blancs.' }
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
      { type: 'choix', q: 'Quand c’est l’été en France, quelle saison est-ce en Australie, dans la moitié sud de la Terre ?', tab: { k: 'orbite', montre: 1 }, sc: { t: 'soleil', s: 'ete' }, options: ['L’été aussi', 'L’hiver', 'Le printemps'], bon: 'L’hiver',
        aide: 'Quand le nord penche vers le Soleil, le sud penche de l’autre côté.', savoir: 'Les saisons sont inversées entre le nord et le sud : en Australie, Noël tombe en été !' },
      { type: 'orbite', q: 'La Terre avance en suivant les flèches. Touche la Terre quand c’est le printemps en France.', tab: { k: 'orbite' }, sc: { t: 'soleil', s: 'printemps' }, bon: 'printemps',
        aide: 'Trouve d’abord l’hiver, là où le nord penche à l’opposé du Soleil. Puis suis les flèches : la saison suivante est le printemps.', savoir: 'Hiver, printemps, été, automne : un tour complet du Soleil, c’est une année.' },
      { type: 'choix', q: 'Combien de temps la Terre met-elle pour faire un tour complet autour du Soleil ?', tab: { k: 'orbite', montre: 1 }, sc: { t: 'soleil' }, options: ['Un jour', 'Un mois', 'Un an'], bon: 'Un an',
        aides: { 'Un jour': 'En un jour, la Terre fait un tour sur elle-même : c’est ce qui donne le jour et la nuit.', 'Un mois': 'Un mois, c’est à peu près le temps que met la Lune pour tourner autour de la Terre.' },
        savoir: 'Un an : 365 jours et un quart, le temps de voir passer les quatre saisons.' }
    ] },
    { id: 'bulletin', titre: 'Le bulletin météo', icone: 'carte', manches: [
      { type: 'carte', q: 'Prépare la carte : de la pluie au nord, du soleil au sud.', sc: { t: 'nuages' }, palette: ['soleil', 'pluie', 'neige'], bulletin: { nord: 'pluie', sud: 'soleil' },
        savoir: 'Sur une carte, le nord est en haut et le sud en bas.' },
      { type: 'carte', q: 'Bulletin du jour : orage à l’est, vent à l’ouest, soleil au sud et pluie au nord.', sc: { t: 'vent' }, palette: T5, bulletin: { est: 'orage', ouest: 'vent', sud: 'soleil', nord: 'pluie' },
        savoir: 'Nord en haut, sud en bas, est à droite, ouest à gauche.' },
      { type: 'carte', q: 'Au centre, sur la montagne, il fait −4 °C et de gros nuages arrivent. Au sud, pas un nuage. À l’ouest, de grosses gouttes. À l’est, des éclairs.', sc: { t: 'nuages', s: 'hiver' }, palette: T5,
        bulletin: { centre: 'neige', sud: 'soleil', ouest: 'pluie', est: 'orage' }, indices: { centre: 'À −4 °C, il fait trop froid pour la pluie : ce sont des flocons qui tombent.' },
        savoir: 'Sous 0 °C, les nuages donnent de la neige, pas de la pluie.' },
      { type: 'choix', q: 'Le vent souffle de l’ouest. Demain, vers où ira la pluie qui est à l’ouest de l’île ?', tab: { k: 'carte', montre: { ouest: 'pluie', sud: 'soleil' } }, sc: { t: 'vent' }, options: ['Vers l’océan, encore plus à l’ouest', 'Vers le centre, puis vers l’est', 'Elle ne bougera pas'], bon: 'Vers le centre, puis vers l’est',
        aide: 'Le vent d’ouest vient de l’ouest : il pousse les nuages devant lui, de l’autre côté.', savoir: 'Les météorologues regardent d’où vient le vent pour prévoir où iront les nuages.' }
    ] },
    { id: 'alerte', titre: 'Alerte orage', icone: 'orage', manches: [
      { type: 'choix', q: 'Compte les secondes entre l’éclair et le tonnerre. Le son met environ 3 secondes pour parcourir 1 km. À quelle distance est l’orage ?', tab: { k: 'compte', sec: 6 }, sc: { t: 'orage' }, options: ['1 km', '2 km', '6 km'], bon: '2 km',
        aide: 'Tu as compté 6 secondes. Le son fait 1 km toutes les 3 secondes : combien de fois 3 dans 6 ?', savoir: '6 secondes ÷ 3 = 2 km. Plus on compte longtemps, plus l’orage est loin.' },
      { type: 'choix', q: 'Nouvel éclair ! Compte encore. À quelle distance est l’orage maintenant ?', tab: { k: 'compte', sec: 3 }, sc: { t: 'orage' }, options: ['1 km', '3 km', '9 km'], bon: '1 km',
        aide: 'Cette fois, 3 secondes seulement. Le son fait 1 km en 3 secondes.', savoir: '3 secondes : 1 km. L’orage se rapproche, il est temps de rentrer !' },
      { type: 'choix', q: 'Pourquoi voit-on l’éclair avant d’entendre le tonnerre ?', sc: { t: 'orage' }, options: ['Le tonnerre part plus tard', 'La lumière va beaucoup plus vite que le son', 'Nos yeux sont plus près que nos oreilles'], bon: 'La lumière va beaucoup plus vite que le son',
        aide: 'L’éclair et le tonnerre partent en même temps. Mais l’un des deux voyage bien plus vite que l’autre…', savoir: 'La lumière arrive presque tout de suite. Le son, lui, avance à environ 340 mètres par seconde.' },
      { type: 'choix', q: 'L’orage arrive. Où se mettre à l’abri ?', sc: { t: 'orage' }, options: ['Sous un grand arbre', 'Au sommet de la colline', 'Dans une maison ou une voiture fermée'], bon: 'Dans une maison ou une voiture fermée',
        aides: { 'Sous un grand arbre': 'Surtout pas ! La foudre frappe souvent ce qui est haut et isolé, comme un arbre.', 'Au sommet de la colline': 'Surtout pas ! Tout en haut, on est le point le plus élevé : c’est là que la foudre risque de tomber.' },
        savoir: 'Une maison ou une voiture fermée protègent de la foudre. On s’éloigne des arbres et des sommets.' },
      { type: 'choix', genre: 'nuage', q: 'Quel nuage fabrique les orages ?', sc: { t: 'orage' }, options: ['cumulus', 'stratus', 'cumulonimbus', 'cirrus'], bon: 'cumulonimbus',
        aide: 'C’est le géant sombre, haut comme une montagne, au sommet aplati.', savoir: 'Le cumulonimbus peut monter à plus de 10 km de haut !' },
      { type: 'choix', q: 'L’orage s’éloigne et le Soleil revient alors qu’il pleut encore. Pour voir l’arc-en-ciel, où doit se trouver le Soleil ?', sc: { t: 'pluie', arc: 1 }, options: ['En face de moi', 'Dans mon dos', 'Juste au-dessus de ma tête'], bon: 'Dans mon dos',
        aide: 'La lumière du Soleil doit entrer dans les gouttes de pluie, puis revenir vers tes yeux.', savoir: 'L’arc-en-ciel apparaît toujours à l’opposé du Soleil : sa lumière entre dans les gouttes, s’y reflète et ressort séparée en couleurs.' },
      { type: 'choix', q: 'Dernier relevé : le thermomètre indique −2 °C et de gros nuages gris arrivent. Que va-t-il tomber ?', tab: { k: 'thermo', v: -2 }, sc: { t: 'nuages', s: 'hiver', gel: 1 }, options: ['De la pluie', 'De la neige', 'Rien du tout'], bon: 'De la neige',
        aide: 'Lis le thermomètre : il fait moins de 0 °C. À cette température, l’eau gèle.', ap: { t: 'neige' }, savoir: 'Sous 0 °C, il neige. Bravo : tu sais lire le ciel et les instruments comme un vrai météorologue !' }
    ] }
  ];

  // Le cycle de l'eau, étape par étape : ce qu'on demande, l'aide si on touche autre chose, ce qu'on retient.
  var CYCLE = [
    { cible: 'soleil', n: 3, q: 'Qu’est-ce qui chauffe la mer ? Touche-le trois fois pour chauffer l’eau.', aide: 'C’est le Soleil qui chauffe la mer. Touche le Soleil.',
      nom: 'Évaporation', savoir: 'L’eau chauffée par le Soleil se change en vapeur d’eau, un gaz invisible qui monte dans l’air. (Ici, on l’a dessinée pour la suivre.)' },
    { cible: 'vapeur', n: 3, q: 'La vapeur monte. Là-haut, l’air est froid : touche chaque bouffée de vapeur pour la refroidir.', aide: 'Touche les bouffées de vapeur qui montent au-dessus de la mer.',
      nom: 'Condensation', savoir: 'En refroidissant, la vapeur redevient de minuscules gouttes d’eau. Ensemble, elles forment un nuage.' },
    { cible: 'nuage', n: 3, q: 'Le vent pousse le nuage vers la montagne. Touche le nuage pour souffler dessus.', aide: 'Touche le nuage pour le pousser vers la montagne.',
      nom: 'Le voyage du nuage', savoir: 'Le vent emporte le nuage. Au-dessus de la montagne, l’air est encore plus froid : les gouttelettes se rassemblent et grossissent.' },
    { cible: 'nuage', n: 1, q: 'Les gouttes sont devenues trop lourdes pour flotter. Touche le nuage pour le faire pleuvoir.', aide: 'Touche le gros nuage gris au-dessus de la montagne.',
      nom: 'Précipitations', savoir: 'L’eau retombe : en pluie, ou en neige quand il fait très froid, comme au sommet de la montagne.' },
    { cible: 'bouee', n: 4, q: 'Suis l’eau de pluie jusqu’à la mer : touche les bouées de la rivière, de la plus haute à la plus basse.', aide: 'L’eau coule toujours vers le bas. Commence par la bouée la plus haute, près de la montagne, puis descends.',
      nom: 'Ruissellement', savoir: 'L’eau descend par les ruisseaux et les rivières jusqu’à la mer. Une partie s’infiltre aussi dans le sol. Et le cycle recommence !' }
  ];

  var M = { 4: quatre, 7: sept, OPT: OPT, CYCLE: CYCLE };
  if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.METEO = M;
})(this);
