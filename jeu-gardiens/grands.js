/* Les gardiens de la planète, la série difficile : mesurer, calculer, comparer, choisir avec un budget.
 * Chaque question de calcul est fabriquée à chaque partie : { k: son modèle, n: ses nombres, q, doc, r: la réponse, u: l'unité, astuce, detail }.
 * verifier.js refait tous les calculs à part, à partir de k et n.
 * Les consommations, les prix et les gains sont des valeurs d'exemple, arrondies : le jeu le dit. */
(function () {
  'use strict';
  var M = window.MISSIONS;
  function au(h, l) { return l[Math.min(l.length - 1, Math.floor(h() * l.length))]; }
  function nb(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0'); }
  function melange(t, h) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = Math.floor(h() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }

  var FAIT = {
    /* --- L'électricité --- */
    kwh: function (h) {
      var a = au(h, [['Un radiateur', 'allumé', 1500, [2, 4, 6]], ['Un four', 'allumé', 2000, [2, 3, 4]], ['Un chauffe-eau', 'en marche', 3000, [2, 3, 4]]]), t = au(h, a[3]), p = a[2];
      return { n: { p: p, t: t }, q: a[0] + ' de ' + nb(p) + ' W reste ' + a[1] + ' ' + t + ' heures. Combien de kWh consomme-t-il ?', doc: { t: 'fiche', d: 'eclair', l: [['Énergie', 'puissance × durée'], ['1 kWh', '1 000 W pendant 1 heure']] }, r: p * t / 1000, u: 'kWh',
        astuce: 'Multiplie la puissance par le nombre d’heures : tu obtiens des wattheures. Puis divise par 1 000.', detail: nb(p) + ' × ' + t + ' = ' + nb(p * t) + ' Wh, et ' + nb(p * t) + ' ÷ 1 000 = ' + nb(p * t / 1000) + ' kWh.' };
    },
    veille: function (h) {
      var p = au(h, [5, 10, 15]), j = au(h, [50, 100, 200]);
      return { n: { p: p, j: j }, q: 'Une box reste branchée jour et nuit : elle consomme ' + p + ' W. Combien de kWh en ' + j + ' jours ?', doc: { t: 'fiche', d: 'eclair', l: [['La box', p + ' W'], ['Une journée', '24 heures'], ['1 kWh', '1 000 Wh']] }, r: p * 24 * j / 1000, u: 'kWh',
        astuce: 'Cherche d’abord ce que la box consomme en une journée de 24 heures, puis en ' + j + ' jours. À la fin, divise par 1 000.', detail: p + ' × 24 = ' + p * 24 + ' Wh par jour ; ' + p * 24 + ' × ' + j + ' = ' + nb(p * 24 * j) + ' Wh, soit ' + nb(p * 24 * j / 1000) + ' kWh.' };
    },
    lampes: function (h) {
      var n = au(h, [2, 3, 4, 5]), t = au(h, [4, 5]), j = au(h, [100, 200]);
      return { n: { n: n, t: t, j: j }, q: 'On remplace ' + n + ' lampes de 50 W par ' + n + ' lampes à LED de 10 W. Elles brillent ' + t + ' heures par jour. Combien de kWh économise-t-on en ' + j + ' jours ?', doc: { t: 'fiche', d: 'ampoule', l: [['Ancienne lampe', '50 W'], ['Lampe à LED', '10 W'], ['Durée', t + ' h par jour']] }, r: 40 * n * t * j / 1000, u: 'kWh',
        astuce: 'Chaque lampe économise 50 − 10 = 40 W. Compte toutes les lampes, puis toutes les heures.', detail: '40 × ' + n + ' = ' + 40 * n + ' W de moins ; ' + t + ' × ' + j + ' = ' + nb(t * j) + ' heures ; ' + 40 * n + ' × ' + nb(t * j) + ' = ' + nb(40 * n * t * j) + ' Wh, soit ' + nb(40 * n * t * j / 1000) + ' kWh.' };
    },
    /* --- L'eau --- */
    douche: function (h) {
      var a = au(h, [12, 14, 15]), b = au(h, [6, 7, 8]), t = au(h, [5, 6, 7, 8]);
      return { n: { a: a, b: b, t: t }, q: 'On change le pommeau de douche. Combien de litres économise-t-on sur une douche de ' + t + ' minutes ?', doc: { t: 'fiche', d: 'eau', l: [['Ancien pommeau', a + ' L par minute'], ['Pommeau économe', b + ' L par minute']] }, r: (a - b) * t, u: 'L',
        astuce: 'Combien de litres gagne-t-on à chaque minute ? Multiplie ensuite par la durée.', detail: a + ' − ' + b + ' = ' + (a - b) + ' L par minute ; ' + (a - b) + ' × ' + t + ' = ' + (a - b) * t + ' L.' };
    },
    fuite: function (h) {
      var d = au(h, [2, 3, 4, 5]);
      return { n: { d: d }, q: 'Un robinet qui goutte perd ' + d + ' litres par heure. Combien de litres perd-il en une semaine ?', doc: { t: 'fiche', d: 'robinet', l: [['La fuite', d + ' L par heure'], ['Un jour', '24 heures'], ['Une semaine', '7 jours']] }, r: d * 168, u: 'L',
        astuce: 'Calcule d’abord la perte d’une journée : 24 heures. Puis multiplie par 7.', detail: d + ' × 24 = ' + d * 24 + ' L par jour ; ' + d * 24 + ' × 7 = ' + nb(d * 168) + ' L. Un joint neuf suffit souvent à tout arrêter !' };
    },
    cubes: function (h) {
      var n = au(h, [2, 3, 4, 5]), c = au(h, [100, 120, 150]), j = au(h, [100, 200]);
      return { n: { n: n, c: c, j: j }, q: 'Une famille de ' + n + ' personnes utilise ' + c + ' litres d’eau par personne et par jour. Combien de mètres cubes en ' + j + ' jours ?', doc: { t: 'fiche', d: 'chateauEau', l: [['Par personne', c + ' L par jour'], ['1 m³', '1 000 L']] }, r: n * c * j / 1000, u: 'm³',
        astuce: 'Trouve d’abord les litres de toute la famille en un jour, puis en ' + j + ' jours. Un mètre cube, c’est 1 000 litres.', detail: n + ' × ' + c + ' = ' + nb(n * c) + ' L par jour ; × ' + j + ' = ' + nb(n * c * j) + ' L, soit ' + nb(n * c * j / 1000) + ' m³.' };
    },
    /* --- La semaine de la cantine : trois questions sur le même graphique --- */
    total: function (h, s) { return { n: { v: s.v }, q: 'Voici le poids des restes jetés à la cantine. Combien de kilos en tout, du lundi au vendredi ?', doc: { t: 'barres', v: s.v, e: ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.'], u: 'kg' }, r: s.t, u: 'kg',
      astuce: 'Lis la hauteur de chaque barre, puis additionne les cinq nombres.', detail: s.v.join(' + ') + ' = ' + s.t + ' kg.' }; },
    moyenne: function (h, s) { return { n: { v: s.v }, q: 'Combien de kilos jette-t-on en moyenne par jour ?', doc: { t: 'barres', v: s.v, e: ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.'], u: 'kg' }, r: s.t / 5, u: 'kg',
      astuce: 'La moyenne, c’est le total partagé en parts égales entre les 5 jours.', detail: s.t + ' ÷ 5 = ' + s.t / 5 + ' kg par jour. C’est comme si toutes les barres avaient la même hauteur.' }; },
    objectif: function (h, s) { return { n: { v: s.v, p: s.p }, q: 'La semaine prochaine, la cantine veut jeter ' + s.p + ' % de moins. Combien de kilos au plus pour toute la semaine ?', doc: { t: 'barres', v: s.v, e: ['lun.', 'mar.', 'mer.', 'jeu.', 'ven.'], u: 'kg' }, r: s.t - s.t * s.p / 100, u: 'kg',
      astuce: (s.p === 25 ? '25 %, c’est un quart' : s.p === 50 ? '50 %, c’est la moitié' : s.p + ' %, c’est ' + s.p / 10 + ' dixième' + (s.p > 10 ? 's' : '')) + ' du total. Enlève cette part au total de la semaine.', detail: s.p + ' % de ' + s.t + ' = ' + s.t * s.p / 100 + ' kg ; ' + s.t + ' − ' + s.t * s.p / 100 + ' = ' + (s.t - s.t * s.p / 100) + ' kg.' }; },
    /* --- Deux frigos --- */
    gapAn: function (h, s) { return { n: s, q: 'Combien d’euros d’électricité le frigo B coûte-t-il de plus que le frigo A chaque année ?', doc: { t: 'table', l: s.table }, r: s.g, u: '€', astuce: 'Cherche combien de kWh le frigo B consomme en plus. Chaque kWh coûte 0,20 € : 10 kWh coûtent donc 2 €.', detail: s.kb + ' − ' + s.ka + ' = ' + (s.kb - s.ka) + ' kWh de plus ; ' + (s.kb - s.ka) + ' × 0,20 = ' + s.g + ' €.' }; },
    annees: function (h, s) { return { n: s, q: 'Le frigo A est plus cher à l’achat, mais il fait économiser ' + s.g + ' € par an. Au bout de combien d’années le prix en plus est-il rattrapé ?', doc: { t: 'table', l: s.table }, r: s.a, u: 'ans', astuce: 'Calcule la différence de prix. Combien de fois faut-il économiser ' + s.g + ' € pour la rattraper ?', detail: s.pa + ' − ' + s.pb + ' = ' + (s.pa - s.pb) + ' € ; ' + (s.pa - s.pb) + ' ÷ ' + s.g + ' = ' + s.a + ' ans.' }; },
    dixAns: function (h, s) { return { n: s, q: 'Au bout de 10 ans, combien d’euros aura-t-on économisés en tout avec le frigo A, une fois son prix en plus rattrapé ?', doc: { t: 'table', l: s.table }, r: 10 * s.g - (s.pa - s.pb), u: '€', astuce: 'Compte les économies de 10 années, puis enlève ce qu’on a payé en plus à l’achat.', detail: '10 × ' + s.g + ' = ' + 10 * s.g + ' € ; ' + 10 * s.g + ' − ' + (s.pa - s.pb) + ' = ' + (10 * s.g - (s.pa - s.pb)) + ' €.' }; },
    /* --- Les trajets --- */
    autoKg: function (h) { var d = au(h, [10, 15, 20, 25, 30]); return { n: { d: d }, q: 'Une voiture fait ' + d + ' km. Combien de kilos de CO₂ sortent de son moteur ?', doc: { t: 'co2' }, r: d * 200 / 1000, u: 'kg', astuce: 'Multiplie 200 grammes par le nombre de kilomètres. Puis transforme les grammes en kilos.', detail: '200 × ' + d + ' = ' + nb(200 * d) + ' g, soit ' + d / 5 + ' kg.' }; },
    partage: function (h) { var d = au(h, [6, 8, 10, 12]), n = au(h, [2, 4]); return { n: { d: d, n: n }, q: n + ' amis partagent une seule voiture pour un trajet de ' + d + ' km. Combien de grammes de CO₂ par personne ?', doc: { t: 'co2' }, r: 200 * d / n, u: 'g', astuce: 'Calcule le CO₂ de la voiture pour tout le trajet, puis partage-le entre les passagers.', detail: '200 × ' + d + ' = ' + nb(200 * d) + ' g ; ' + nb(200 * d) + ' ÷ ' + n + ' = ' + nb(200 * d / n) + ' g chacun. Une voiture bien remplie pollue bien moins par personne.' }; },
    semaineBus: function (h) { var d = au(h, [4, 5, 6, 8, 9, 12]); return { n: { d: d }, q: 'Une personne va seule en voiture à son travail, à ' + d + ' km, et revient le soir, 5 jours par semaine. Si elle prend le bus, combien de kilos de CO₂ évite-t-elle en une semaine ?', doc: { t: 'co2' }, r: d, u: 'kg', astuce: 'Chaque kilomètre en bus évite 200 − 100 = 100 g. Compte tous les kilomètres : aller, retour, et 5 jours.', detail: d + ' × 2 × 5 = ' + 10 * d + ' km ; ' + 10 * d + ' × 100 = ' + nb(1000 * d) + ' g, soit ' + d + ' kg.' }; },
    /* --- Le terrain à planter : trois questions qui s'enchaînent --- */
    aire: function (h, s) { return { n: s, q: 'La ville va planter un petit bois sur ce terrain. Quelle est son aire ?', doc: { t: 'terrain', a: s.a, b: s.b }, r: s.a * s.b, u: 'm²', astuce: 'L’aire d’un rectangle, c’est la longueur multipliée par la largeur.', detail: s.a + ' × ' + s.b + ' = ' + nb(s.a * s.b) + ' m².' }; },
    part: function (h, s) { return { n: s, q: 'On plante des arbres sur ' + s.p + ' % des ' + nb(s.a * s.b) + ' m². Le reste devient une prairie. Combien de mètres carrés pour les arbres ?', doc: { t: 'terrain', a: s.a, b: s.b, p: s.p }, r: s.a * s.b * s.p / 100, u: 'm²', astuce: s.p === 25 ? '25 %, c’est un quart : partage l’aire en 4.' : s.p === 50 ? '50 %, c’est la moitié.' : '75 %, c’est trois quarts : partage l’aire en 4, puis prends 3 parts.', detail: s.p + ' % de ' + nb(s.a * s.b) + ' = ' + nb(s.a * s.b * s.p / 100) + ' m².' }; },
    plants: function (h, s) { var z = s.a * s.b * s.p / 100; return { n: s, q: 'Pour bien grandir, chaque arbre a besoin de ' + s.e + ' m². Combien d’arbres peut-on planter sur ' + nb(z) + ' m² ?', doc: { t: 'terrain', a: s.a, b: s.b, p: s.p }, r: z / s.e, u: 'arbres', astuce: 'Combien de fois ' + s.e + ' m² tiennent-ils dans ' + nb(z) + ' m² ?', detail: nb(z) + ' ÷ ' + s.e + ' = ' + nb(z / s.e) + ' arbres.' }; },
    /* --- Les oiseaux --- */
    baisse: function (h) { var c = au(h, [[80, 60, 25], [50, 40, 20], [200, 150, 25], [60, 30, 50], [40, 30, 25], [100, 70, 30]]), m1 = c[0] - Math.round((c[0] - c[1]) / 3), m2 = c[0] - Math.round((c[0] - c[1]) * 2 / 3); return { n: { a: c[0], b: c[1] }, q: 'Chaque printemps, des habitants comptent les hirondelles du quartier. Entre la première et la dernière année, de quel pourcentage leur nombre a-t-il baissé ?', doc: { t: 'barres', v: [c[0], m1, m2, c[1]], e: ['an 1', 'an 2', 'an 3', 'an 4'], u: '' }, r: c[2], u: '%',
      astuce: 'Combien d’hirondelles ont disparu ? Compare ce nombre à celui de la première année : quelle part est-ce, sur 100 ?', detail: c[0] + ' − ' + c[1] + ' = ' + (c[0] - c[1]) + ' hirondelles de moins, sur ' + c[0] + ' au départ : ' + (c[0] - c[1]) + '/' + c[0] + ' = ' + c[2] + ' %.' }; }
  };
  var DECOR = {
    semaine: function (h) { var m = au(h, [8, 12, 16]), p = au(h, [25, 50, 10, 20].filter(function (x) { return (m * 5 * x) % 100 === 0; })), e = melange(au(h, [[-3, -1, 0, 1, 3], [-4, -2, 1, 2, 3], [-5, -1, 0, 2, 4]]), h); return { v: e.map(function (x) { return m + x; }), t: 5 * m, p: p }; },
    frigos: function (h) {
      var g = au(h, [20, 30, 40]), a = au(h, [3, 4, 5, 6]), ka = au(h, [100, 120, 150]), pb = au(h, [350, 400, 450]), s = { g: g, a: a, ka: ka, kb: ka + g * 5, pb: pb, pa: pb + g * a };
      s.table = [['', 'Frigo A', 'Frigo B'], ['Prix', s.pa + ' €', s.pb + ' €'], ['En un an', s.ka + ' kWh', s.kb + ' kWh'], ['1 kWh coûte', '0,20 €', '0,20 €']]; return s;
    },
    terrain: function (h) { return { a: au(h, [60, 80, 100]), b: au(h, [20, 40, 50]), p: au(h, [25, 50, 75]), e: au(h, [5, 10]) }; }
  };
  function fabriquer(e, h) {
    h = h || Math.random; var s = e.decor ? DECOR[e.decor](h) : null;
    return e.modeles.map(function (k) { var q = FAIT[k](h, s); q.k = k; ['q', 'astuce', 'detail'].forEach(function (c) { q[c] = q[c].replace(/(\d) (?=(?:W|k?Wh|kWh|L|km|kg|g|m²|m³|€|%|ans|heures|litres|jours)(?![a-zà-ÿ]))/g, '$1\u00a0'); }); return q; });
  }

  /* Choisir avec un budget : toutes les combinaisons sont essayées pour connaître la meilleure. */
  function meilleurs(cartes, budget) {
    var best = 0, l = [], n = 1 << cartes.length, i, j, c, g;
    for (i = 0; i < n; i++) { for (c = g = j = 0; j < cartes.length; j++) if (i >> j & 1) { c += cartes[j].cout; g += cartes[j].gain; } if (c <= budget) { l.push(g); if (g > best) best = g; } }
    return { gain: best, tous: l };
  }

  var CHOIX = ' (valeurs d’exemple, arrondies)';
  M['9'] = [
    { id: 'kwh', titre: 'Les kilowattheures', icone: 'eclair', ville: 'energie', savoir: 'Sur une facture, on paie des kilowattheures (kWh) : la puissance d’un appareil multipliée par sa durée. Un petit appareil toujours branché peut finir par coûter plus cher qu’un gros qui sert peu.',
      etapes: [{ type: 'calcul', modeles: ['kwh', 'veille', 'lampes'], consigne: 'Combien d’énergie ? Lis la fiche, calcule, puis tape ta réponse.' }] },
    { id: 'litres', titre: 'Goutte à goutte', icone: 'robinet', ville: 'riviere', savoir: 'En France, une personne utilise environ 150 litres d’eau par jour à la maison. On n’en boit qu’un tout petit peu : la douche et les toilettes en prennent la plus grande part.',
      etapes: [{ type: 'calcul', modeles: ['douche', 'fuite', 'cubes'], consigne: 'Où part l’eau ? Lis la fiche, calcule, puis tape ta réponse.' }] },
    { id: 'semaine', titre: 'Le bilan de la semaine', icone: 'poubelle', ville: 'rues', savoir: 'Peser les restes suffit souvent à les faire baisser : on voit le problème, on se sert un peu moins, et on reprend si on a encore faim.',
      etapes: [{ type: 'calcul', decor: 'semaine', modeles: ['total', 'moyenne', 'objectif'], consigne: 'Lis le graphique de la cantine, calcule, puis tape ta réponse.' }] },
    { id: 'budget', titre: 'Choisir avec un budget', icone: 'maison', ville: 'facades', savoir: 'Le geste le plus cher n’est pas toujours le plus utile : réparer une fuite coûte quelques euros. Pour comparer, on regarde ce que chaque euro permet d’économiser.',
      etapes: [
        { type: 'budget', budget: 150, but: 1000, unite: 'kWh', consigne: 'Avec 150 €, fais économiser au moins 1 000 kWh par an à cette maison.' + CHOIX,
          cartes: [{ nom: 'Thermostat programmable', cout: 120, gain: 900 }, { nom: 'Rideaux épais', cout: 80, gain: 350 }, { nom: 'Ampoules à LED', cout: 40, gain: 250 }, { nom: 'Joints de fenêtres', cout: 30, gain: 300 }, { nom: 'Prises à interrupteur', cout: 20, gain: 150 }, { nom: 'Couvercles de casseroles', cout: 15, gain: 60 }] },
        { type: 'budget', budget: 60, mieux: true, unite: 'L', consigne: 'Avec 60 €, trouve le choix qui économise le plus d’eau en un an.' + CHOIX,
          cartes: [{ nom: 'Bac pour l’eau de pluie', cout: 45, gain: 14000 }, { nom: 'Chasse d’eau à 2 boutons', cout: 35, gain: 16000 }, { nom: 'Pommeau économe', cout: 25, gain: 15000 }, { nom: 'Embouts de robinets', cout: 10, gain: 8000 }, { nom: 'Joint contre la fuite', cout: 5, gain: 20000 }, { nom: 'Sablier de douche', cout: 5, gain: 6000 }] }
      ] },
    { id: 'frigos', titre: 'Le vrai prix', icone: 'boucle', ville: 'parc', savoir: 'L’étiquette énergie va de A (très économe) à G. Mais un appareil qui marche encore n’est pas à jeter : le garder et le réparer évite d’en fabriquer un neuf.',
      etapes: [{ type: 'calcul', decor: 'frigos', modeles: ['gapAn', 'annees', 'dixAns'], consigne: 'Deux frigos, deux prix… Lis le tableau, calcule, puis tape ta réponse.' }] },
    { id: 'co2', titre: 'Le poids d’un trajet', icone: 'bus', ville: 'transport', savoir: 'Le CO₂ est un gaz invisible qui garde la chaleur autour de la Terre. En brûlant de l’essence, une voiture en rejette plus lourd que l’essence elle-même : le carbone s’attache à l’oxygène de l’air.',
      etapes: [{ type: 'calcul', modeles: ['autoKg', 'partage', 'semaineBus'], consigne: 'Compare les trajets avec le tableau, calcule, puis tape ta réponse.' }] },
    { id: 'terrain', titre: 'Un bois en ville', icone: 'pousse', ville: 'arbres', savoir: 'En été, un quartier planté d’arbres est plus frais qu’un quartier tout en goudron : les feuilles font de l’ombre et rejettent de la vapeur d’eau.',
      etapes: [{ type: 'calcul', decor: 'terrain', modeles: ['aire', 'part', 'plants'], consigne: 'Prépare la plantation. Calcule, puis tape ta réponse.' }] },
    { id: 'enquete', titre: 'L’enquête des hirondelles', icone: 'roseaux', ville: 'vie', savoir: 'De vrais comptages d’oiseaux sont faits par des habitants, puis étudiés par des scientifiques. Plus il y a de personnes qui comptent de la même façon, plus le résultat est sûr.',
      etapes: [
        { type: 'calcul', modeles: ['baisse'], consigne: 'Lis le graphique, calcule, puis tape ta réponse.' },
        { type: 'ordonner', debut: 'On commence', fin: 'On termine', consigne: 'Les hirondelles bâtissent leur nid avec de la boue. En manquent-elles ? Remets l’enquête scientifique dans l’ordre.',
          aide: 'Indice : on part de ce qu’on a vu, on propose une explication, on la teste, on compare les résultats, et seulement après, on conclut.',
          cartes: [{ d: 'heron', nom: 'Observer', detail: 'moins d’oiseaux ?' }, { d: 'ampoule', nom: 'Supposer', detail: 'pas assez de boue ?' }, { d: 'pelle', nom: 'Tester', detail: 'boue dans une rue sur deux' }, { d: 'cahier', nom: 'Comparer', detail: 'on compte les nids' }, { d: 'bien', nom: 'Conclure', detail: 'idée juste ou non ?' }] },
        { type: 'quiz', consigne: 'Une dernière question, comme les scientifiques.', questions: [{ q: 'Dans les rues avec de la boue, on compte 12 nids. Dans les rues sans boue, 4. Que peut-on dire ?', choix: [
          { nom: 'La boue semble aider les hirondelles : il faut recommencer pour en être sûr', ok: 1, msg: 'Oui ! Le résultat va dans le sens de l’idée. On recommence ailleurs et plus longtemps pour vérifier que ce n’est pas un hasard.' },
          { nom: 'C’est prouvé pour toujours et partout', msg: 'Une seule expérience, dans un seul quartier, ne suffit pas : le hasard a pu jouer.' },
          { nom: 'La boue ne change rien', msg: 'Compare les deux nombres : 12 nids, c’est trois fois plus que 4.' }] }] }
      ] }
  ];
  M.FAIT = FAIT; M.fabriquer = fabriquer; M.meilleurs = meilleurs; M.nb = nb;
  M.CO2 = [['Voiture (toute la voiture)', '200 g par km'], ['Bus (par passager)', '100 g par km'], ['Train (par passager)', '10 g par km'], ['Vélo, marche', '0 g']];
})();
