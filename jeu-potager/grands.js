// Le potager des saisons : la série difficile (16 missions, quatre par saison). Pourcentages, chaînes alimentaires, lecture de
// courbes, rotation des cultures, plan à contraintes, dates… Les problèmes tirent leurs nombres au sort : on peut rejouer sans
// connaître la réponse. Rien ne touche au DOM : verifier.js rejoue chaque tirage des centaines de fois dans Node.
(function (racine) {
  'use strict';
  var P = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Potager;

  Object.assign(P.NOMS, {
    co2: ['Dioxyde de carbone', 'le dioxyde de carbone'], oxygene: ['Oxygène', 'l’oxygène'], sucre: ['Sucre', 'le sucre'], goutte: ['Eau', 'l’eau'], soleil: ['Lumière', 'la lumière'],
    epervier: ['Épervier', 'l’épervier'], carton: ['Carton brun', 'le carton brun'], paille: ['Paille', 'la paille'], tonte: ['Herbe coupée', 'l’herbe coupée'],
    pissenlit: ['Pissenlit', 'le pissenlit'], erable: ['Érable', 'l’érable'], bardane: ['Bardane', 'la bardane'], coco: ['Noix de coco', 'la noix de coco'], nenuphar: ['Nénuphar', 'le nénuphar'], gland: ['Gland du chêne', 'le gland du chêne']
  });
  Object.assign(P.RECOLTES, {
    betterave: { nom: 'Betterave', faits: ['Une « graine » de betterave en cache souvent plusieurs : après la levée, on ne garde que la plus belle pousse.', 'La betterave sucrière, sa cousine blanche, donne une grande partie du sucre d’Europe.'] },
    epinard: { nom: 'Épinard', faits: ['L’épinard doit sa couleur à la chlorophylle, le pigment vert qui capte la lumière.', 'Il aime la fraîcheur : quand les jours sont longs et chauds, il fleurit et ses feuilles durcissent.'] },
    puceron: { nom: 'Puceron', faits: ['En été, les pucerons femelles font des petits sans mâle : la colonie grandit très vite.', 'Il rejette un liquide sucré, le miellat. Des fourmis le récoltent et, en échange, défendent les pucerons.'] },
    mesange: { nom: 'Mésange', faits: ['Une mésange charbonnière pèse environ 18 grammes, à peu près comme trois morceaux de sucre.', 'Pour nourrir leurs petits, les parents rapportent au nid des centaines d’insectes par jour.'] },
    escargot: { nom: 'Escargot', faits: ['Quand il fait trop sec, l’escargot ferme sa coquille avec un voile et attend la pluie.', 'Sa langue porte des milliers de dents minuscules : elle râpe les feuilles.'] },
    asperge: { nom: 'Asperge', faits: ['Au printemps, quand il fait chaud, une asperge peut grandir de plus de 10 centimètres en un seul jour.', 'Un pied d’asperge donne pendant dix ans ou plus : lui ne change pas de place.'] },
    chouFleur: { nom: 'Chou-fleur', faits: ['Le chou-fleur, le brocoli et le chou de Bruxelles sont une seule et même espèce, transformée peu à peu par les jardiniers.', 'C’est un gourmand : il épuise la terre. On évite de le replanter au même endroit l’année suivante.'] },
    ail: { nom: 'Ail', faits: ['On plante une seule gousse, et elle devient une tête entière.', 'L’ail a besoin du froid de l’hiver pour bien former ses gousses.'] },
    oignon: { nom: 'Oignon', faits: ['L’oignon est un bulbe : des couches de feuilles gonflées de réserves.', 'Quand on le coupe, il libère un gaz piquant : voilà pourquoi il fait pleurer.'] },
    mache: { nom: 'Mâche', faits: ['La mâche résiste à de fortes gelées : on la cueille en plein hiver.', 'Ses rosettes poussent au ras du sol, là où il fait un peu moins froid.'] },
    artichaut: { nom: 'Artichaut', faits: ['L’artichaut est un bouton de fleur. On mange le bas des feuilles qui l’entourent, et son cœur.', 'Le même pied vit plusieurs années. En hiver, on le couvre de paille, car il craint le grand froid.'] },
    crapaud: { nom: 'Crapaud', faits: ['Un crapaud commun peut vivre plus de dix ans. La nuit, il chasse limaces et insectes.', 'Au printemps, il retourne souvent pondre dans la mare où il est né.'] }
  });

  Object.assign(P.BACS, {
    photo: [{ id: 'prend', nom: 'La plante le prend' }, { id: 'fabrique', nom: 'La plante le fabrique' }],
    recette: [{ id: 'matVerte', nom: 'Matière verte' }, { id: 'matBrune', nom: 'Matière brune' }],
    voyage: [{ id: 'parVent', nom: 'Par le vent' }, { id: 'parBetes', nom: 'Par les animaux' }, { id: 'parEau', nom: 'Sur l’eau' }]
  });
  Object.assign(P.AIDES_BACS, {
    prend: 'Ici, on range ce qui entre dans la plante, par les racines ou par les feuilles. Est-ce le cas pour {le} ?', fabrique: 'Ici, on range ce qui se forme dans la feuille, grâce à la lumière. Est-ce le cas pour {le} ?',
    matVerte: 'Ce seau-ci reçoit ce qui est frais, mou et plein d’eau. Est-ce le cas pour {le} ?', matBrune: 'Ce seau-ci reçoit ce qui est sec et dur, comme du bois mort. Est-ce le cas pour {le} ?',
    parVent: 'Pour s’envoler, il faut être très léger, avec des plumes ou des ailes. Est-ce le cas pour {le} ?', parBetes: 'Les bêtes emportent ce qui s’accroche à leurs poils ou ce qui se mange. Est-ce le cas pour {le} ?', parEau: 'Pour voyager ainsi, il faut flotter longtemps. Est-ce le cas pour {le} ?'
  });
  P.JARDINS.concours = ['courgette:m', 'fraisier', 'tournesol', 'courgette:f', 'pommier', 'fraisier', 'tournesol', 'courgette:f', 'pommier'];

  /* ───────── les problèmes : chaque tirage rend { q, fig, rep, unite, aides: [deux aides], expl } ───────── */
  var M = P.MOIS, JOURS = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
  function de(r, a, b) { return a + Math.floor(r() * (b - a + 1)); }
  function un(r, l) { return l[de(r, 0, l.length - 1)]; }
  function melange(r, l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = de(r, 0, i), z = l[i]; l[i] = l[j]; l[j] = z; } return l; }
  function mois(n) { return (/^[ao]/.test(M[n]) ? 'd’' : 'de ') + M[n]; }
  function moins(n) { return n < 0 ? '−' + -n : String(n); }
  function le(j) { return j === 1 ? '1er' : String(j); }
  var N = '\u00a0';                                   // le nombre et son unité ne se séparent pas
  var C = {
    /* la germination, en pourcentages */
    levee: function (r) {
      var x = un(r, [60, 70, 80, 90]), n = un(r, [20, 30, 40, 50, 60, 70]), v = x * n / 100;
      return { q: 'Le sachet dit : ' + x + N + '% des graines germent. Tu sèmes ' + n + ' graines. Combien vont germer, à peu près ?', fig: ['sachet', { plante: 'betterave', taux: x, graines: n, plants: '?' }], rep: v, unite: 'plants',
        aides: [x + N + '%, c’est ' + x + ' graines sur 100, donc ' + x / 10 + ' graines sur 10.', 'Il y a ' + n / 10 + ' paquets de 10 graines. Calcule ' + n / 10 + ' × ' + x / 10 + '.'], expl: x / 10 + ' graines sur 10 germent : ' + n / 10 + ' × ' + x / 10 + ' = ' + v + ' plants.' };
    },
    taux: function (r) {
      var f = un(r, [[10, 5], [20, 5], [25, 5]]), n = f[0], k = Math.round(n * un(r, [.6, .8, .4]) + (n === 10 ? de(r, 0, 1) : de(r, 0, 2))), v = k * 100 / n, g = melange(r, Array.apply(null, Array(n)).map(function (z, i) { return i; })).slice(0, k);
      return { q: 'Voici ta plaque de semis, une graine par case : ' + n + ' cases. Compte les pousses. Quel pourcentage des graines a germé ?', fig: ['semis', { n: n, cols: f[1], germes: g }], rep: v, unite: '%',
        aides: ['Compte les pousses, puis imagine 100 graines : combien de fois ' + n + ' dans 100 ?', 'Dans 100, il y a ' + 100 / n + ' fois ' + n + '. Multiplie le nombre de pousses par ' + 100 / n + '.'], expl: k + ' pousses sur ' + n + ', c’est ' + k + ' × ' + 100 / n + ' = ' + v + ' sur 100 : ' + v + N + '%.' };
    },
    besoin: function (r) {
      var x = un(r, [50, 60, 70, 80, 90]), n = un(r, [20, 30, 40, 50, 60]), v = x * n / 100;
      return { q: 'Tu veux ' + v + ' plants. Avec ces graines, ' + x + N + '% germent. Combien de graines faut-il semer ?', fig: ['sachet', { plante: 'betterave', taux: x, graines: '?', plants: v }], rep: n, unite: 'graines',
        aides: ['Il faut semer plus de ' + v + ' graines, car certaines ne germeront pas. Avec 10 graines, on obtient ' + x / 10 + ' plants.', 'Combien de fois ' + x / 10 + ' dans ' + v + ' ? À chaque fois, il faut 10 graines.'], expl: v + ' ÷ ' + x / 10 + ' = ' + n / 10 + ' paquets de 10 graines : il en faut ' + n + '.' };
    },
    /* les pucerons : une population qui grandit */
    colonie: function (r) {
      var s = de(r, 5, 25), k = de(r, 3, 4), d = un(r, [3, 4, 5]), v = s, j = [0], suite = [s]; for (var i = 1; i <= k; i++) { v *= 2; j.push(i * d); suite.push(v); }
      return { q: 'Une colonie de ' + s + ' pucerons double tous les ' + d + ' jours. Combien de pucerons au jour ' + k * d + ' ?', fig: ['double', { jours: j, depart: s }], rep: v, unite: 'pucerons',
        aides: ['Doubler, c’est multiplier par 2, à chaque case du tableau. Au jour ' + d + ', il y en a ' + s * 2 + '.', 'Continue : ' + suite.slice(0, 3).join(', puis ') + '… Il faut doubler ' + k + ' fois en tout.'], expl: suite.join(', puis ') + ' : en doublant, une population explose !' };
    },
    chasse: function (r) {
      var c = de(r, 3, 9), j = de(r, 2, 4), v = 50 * c * j;
      return { q: 'Il y a ' + v + ' pucerons. Une coccinelle en mange 50 par jour. Combien de coccinelles faut-il pour tout manger en ' + j + ' jours ?', fig: ['fiches', { l: [['puceron', v + ' pucerons'], ['coccinelle', '50 pucerons par jour'], ['soleil', j + ' jours']] }], rep: c, unite: 'coccinelles',
        aides: ['Cherche d’abord ce que mange une seule coccinelle en ' + j + ' jours.', 'En ' + j + ' jours, une coccinelle mange ' + 50 * j + ' pucerons. Combien de fois ' + 50 * j + ' dans ' + v + ' ?'], expl: 'Une coccinelle mange ' + j + ' × 50 = ' + 50 * j + ' pucerons, et ' + v + ' ÷ ' + 50 * j + ' = ' + c + '.' };
    },
    equilibre: function (r) {
      var b = un(r, [20, 30, 40, 50]), e = b + un(r, [40, 50, 60, 70, 80]), j = de(r, 4, 9), v = (e - b) * j;
      return { q: 'La plante porte ' + v + ' pucerons. Chaque jour, ' + b + ' naissent et ' + e + ' sont mangés. Dans combien de jours n’y en aura-t-il plus ?', fig: ['fiches', { l: [['puceron', v + ' au départ'], ['feuille', b + ' naissent chaque jour'], ['coccinelle', e + ' mangés chaque jour']] }], rep: j, unite: 'jours',
        aides: ['De combien la colonie diminue-t-elle vraiment en un jour ? Compare les mangés et les naissances.', 'Chaque jour, il y en a ' + e + ' − ' + b + ' = ' + (e - b) + ' de moins. Combien de fois ' + (e - b) + ' dans ' + v + ' ?'], expl: 'La colonie perd ' + e + ' − ' + b + ' = ' + (e - b) + ' pucerons par jour, et ' + v + ' ÷ ' + (e - b) + ' = ' + j + ' jours.' };
    },
    /* l'eau */
    pluie: function (r) {
      var L = de(r, 4, 8), l = de(r, 2, 5), p = de(r, 3, 12), v = L * l * p;
      return { q: '1 millimètre de pluie, c’est 1 litre d’eau par mètre carré. Il est tombé ' + p + ' millimètres. Combien de litres ce potager a-t-il reçus ?', fig: ['parcelle', { L: L, l: l }], rep: v, unite: 'litres',
        aides: ['Cherche d’abord l’aire du potager : combien de carrés de 1 mètre de côté ?', 'L’aire est ' + L + ' × ' + l + ' = ' + L * l + ' mètres carrés. Chacun a reçu ' + p + ' litres.'], expl: L + ' × ' + l + ' = ' + L * l + ' mètres carrés, et ' + L * l + ' × ' + p + ' = ' + v + ' litres.' };
    },
    arrosoirs: function (r) {
      var L = de(r, 3, 8), l = de(r, 2, 5), p = un(r, [3, 4, 5, 6]), t = L * l * p; if (t % 10 === 0) return C.arrosoirs(r);
      var v = Math.ceil(t / 10);
      return { q: 'Chaque mètre carré a besoin de ' + p + ' litres d’eau. L’arrosoir contient 10 litres. Combien d’arrosoirs faut-il remplir ?', fig: ['parcelle', { L: L, l: l }], rep: v, unite: 'arrosoirs',
        aides: ['Il faut l’aire, puis le nombre de litres, puis le nombre d’arrosoirs.', 'Il faut ' + L * l + ' × ' + p + ' = ' + t + ' litres. Avec ' + Math.floor(t / 10) + ' arrosoirs, il en manque encore un peu !'], expl: 'Il faut ' + t + ' litres : ' + (v - 1) + ' arrosoirs pleins ne suffisent pas, on en remplit ' + v + '.' };
    },
    citerne: function (r) {
      var a = un(r, [15, 20, 25, 30]), b = un(r, [10, 15, 20, 25]), j = de(r, 5, 12), v = (a + b) * j;
      return { q: 'La cuve d’eau de pluie contient ' + v + ' litres. Chaque jour, on prend ' + a + ' litres pour les tomates et ' + b + ' litres pour les salades. Pendant combien de jours peut-on arroser ?', fig: ['fiches', { l: [['goutte', v + ' litres dans la cuve'], ['tomate', a + ' litres par jour'], ['salade', b + ' litres par jour']] }], rep: j, unite: 'jours',
        aides: ['Combien de litres quittent la cuve en un seul jour ?', 'En un jour : ' + a + ' + ' + b + ' = ' + (a + b) + ' litres. Combien de fois ' + (a + b) + ' dans ' + v + ' ?'], expl: a + ' + ' + b + ' = ' + (a + b) + ' litres par jour, et ' + v + ' ÷ ' + (a + b) + ' = ' + j + ' jours.' };
    },
    /* les courbes : deux plantes mesurées tous les 5 jours. A part vite puis ralentit, B part lentement et la dépasse */
    courbes: function (r) {
      for (;;) {
        var a = [0], b = [0], i, crois = 0, max; for (i = 1; i < 7; i++) { a.push(a[i - 1] + 10 * (i < 3 ? de(r, 1, 2) : de(r, 0, 1))); b.push(b[i - 1] + 10 * (i < 3 ? de(r, 0, 1) : de(r, 1, 2))); }
        for (i = 1; i < 7; i++) if (b[i] > a[i] !== b[i - 1] > a[i - 1]) crois++;
        max = Math.max(a[6], b[6]); if (max > 80 || max < 50 || b[6] <= a[6] + 10 || crois !== 1 || a[1] <= b[1] || a[2] <= b[2]) continue;
        for (i = 1; i < 6; i++) if (a[i] === b[i]) break; if (i < 6) continue;        // les points ne se cachent jamais
        return { a: a, b: b, max: max };
      }
    },
    lecture: function (r) {
      var o = C.courbes(r), i = de(r, 1, 3), j = i + de(r, 2, 3), A = r() < .5, v = A ? o.a : o.b, d = v[j] - v[i]; if (d < 20) return C.lecture(r); var n = A ? 'A' : 'B';
      return { q: 'De combien de centimètres la plante ' + n + ' a-t-elle grandi entre le jour ' + i * 5 + ' et le jour ' + j * 5 + ' ?', fig: ['courbes', o], rep: d, unite: 'cm',
        aides: ['Suis la courbe ' + n + ' (' + (A ? 'trait plein, points ronds' : 'pointillés, points carrés') + ') : lis sa hauteur au jour ' + i * 5 + ', puis au jour ' + j * 5 + '.', 'Au jour ' + i * 5 + ', elle mesure ' + v[i] + N + 'cm. Lis sa hauteur au jour ' + j * 5 + ', puis fais la différence.'], expl: 'Elle passe de ' + v[i] + N + 'cm à ' + v[j] + N + 'cm : ' + v[j] + ' − ' + v[i] + ' = ' + d + N + 'cm.' };
    },
    depasse: function (r) {
      var o = C.courbes(r), k = 1; while (o.b[k] <= o.a[k]) k++;
      return { q: 'On mesure les plantes tous les 5 jours. Quel jour la plante B est-elle plus grande que la plante A pour la première fois ?', fig: ['courbes', o], rep: k * 5, unite: '', avant: 'jour',
        aides: ['Cherche l’endroit où les deux courbes se croisent. La réponse est le premier jour de mesure juste après.', 'Au jour ' + (k - 1) * 5 + ', A mesure ' + o.a[k - 1] + N + 'cm et B ' + o.b[k - 1] + N + 'cm. Regarde la mesure suivante.'], expl: 'Au jour ' + k * 5 + ', B mesure ' + o.b[k] + N + 'cm et A ' + o.a[k] + N + 'cm : B vient de passer devant.' };
    },
    vitesse: function (r) {
      for (;;) { var o = C.courbes(r), i = de(r, 0, 3), v = r() < .5 ? o.a : o.b, d = v[i + 2] - v[i]; if (d >= 20) break; }
      var n = v === o.a ? 'A' : 'B';
      return { q: 'Du jour ' + i * 5 + ' au jour ' + (i + 2) * 5 + ', de combien de centimètres la plante ' + n + ' grandit-elle chaque jour, en moyenne ?', fig: ['courbes', o], rep: d / 10, unite: 'cm par jour',
        aides: ['Cherche de combien elle a grandi en tout, puis partage entre les jours.', 'Elle grandit de ' + d + N + 'cm en 10 jours.'], expl: v[i + 2] + ' − ' + v[i] + ' = ' + d + N + 'cm en 10 jours : ' + d + ' ÷ 10 = ' + d / 10 + N + 'cm par jour.' };
    },
    /* planter en rang : un plant de plus que d'intervalles */
    rang: function (r) {
      var e = un(r, [10, 15, 20, 25]), k = de(r, 7, 20), L = e * k;
      return { q: 'Tu plantes de l’ail tous les ' + e + ' centimètres sur un rang de ' + L + ' centimètres, avec un plant à chaque bout. Combien de plants en tout ?', fig: ['rang', { plante: 'ail', ecart: e, n: '? plants', long: L + ' cm' }], rep: k + 1, unite: 'plants',
        aides: ['Compte d’abord les écarts : combien de fois ' + e + ' dans ' + L + ' ?', 'Il y a ' + k + ' écarts. Dessine un petit rang avec 2 écarts : combien de plants ?'], expl: L + ' ÷ ' + e + ' = ' + k + ' écarts. Avec un plant à chaque bout, il y a un plant de plus : ' + (k + 1) + '.' };
    },
    longueur: function (r) {
      var e = un(r, [12, 15, 20, 25, 30]), n = de(r, 8, 16), v = e * (n - 1);
      return { q: 'Tu as ' + n + ' gousses d’ail. Tu en plantes une tous les ' + e + ' centimètres. Quelle distance entre la première et la dernière ?', fig: ['rang', { plante: 'ail', ecart: e, n: n + ' plants', long: '? cm' }], rep: v, unite: 'cm',
        aides: ['Entre la première et la dernière gousse, combien y a-t-il d’écarts ? Pas ' + n + ' !', 'Avec ' + n + ' plants, il y a ' + (n - 1) + ' écarts de ' + e + N + 'cm.'], expl: n + ' plants, donc ' + (n - 1) + ' écarts : ' + (n - 1) + ' × ' + e + ' = ' + v + N + 'cm.' };
    },
    recolte: function (r) {
      var t = de(r, 9, 25), g = un(r, [8, 10, 12]), p = de(r, 9, 30), v = t * g - p;
      return { q: 'Tu récoltes ' + t + ' têtes d’ail de ' + g + ' gousses. Tu gardes ' + p + ' gousses à replanter. Combien de gousses restent pour la cuisine ?', fig: ['fiches', { l: [['ail', t + ' têtes'], ['graines', g + ' gousses par tête'], ['terre', p + ' gousses à replanter']] }], rep: v, unite: 'gousses',
        aides: ['Cherche d’abord le nombre total de gousses récoltées.', 'En tout : ' + t + ' × ' + g + ' = ' + t * g + ' gousses. Enlève celles que tu replantes.'], expl: t + ' × ' + g + ' = ' + t * g + ', et ' + t * g + ' − ' + p + ' = ' + v + ' gousses.' };
    },
    /* le compost : deux parts de brun pour une part de vert */
    seaux: function (r) {
      var k = de(r, 4, 15), brun = r() < .5, v = brun ? 2 * k : k;
      return { q: 'Ma recette : 2 seaux de matière brune pour 1 seau de matière verte. Le bac contient ' + 3 * k + ' seaux en tout. Combien de seaux de matière ' + (brun ? 'brune' : 'verte') + ' ?', fig: ['seaux', { total: 3 * k + ' seaux en tout' }], rep: v, unite: 'seaux',
        aides: ['Une fois la recette, cela fait 3 seaux. Combien de fois as-tu fait la recette ?', 'La recette a été faite ' + k + ' fois, car ' + k + ' × 3 = ' + 3 * k + '. À chaque fois, ' + (brun ? '2 seaux de brun.' : '1 seau de vert.')], expl: 3 * k + ' ÷ 3 = ' + k + ' recettes' + (brun ? ', et ' + k + ' × 2 = ' + v + ' seaux de brun.' : ', donc ' + v + ' seaux de vert.') };
    },
    tasse: function (r) {
      var f = un(r, [[3, 4, 'trois quarts'], [2, 3, 'deux tiers'], [4, 5, 'quatre cinquièmes']]), k = un(r, [30, 40, 50, 60, 70, 80, 90]), V = k * f[1];
      return { q: 'En pourrissant, le tas perd les ' + f[2] + ' de son volume. Tu avais ' + V + ' litres de déchets. Combien de litres de compost obtiens-tu ?', fig: ['tas', { avant: V + ' litres', part: 1 - f[0] / f[1] }], rep: k, unite: 'litres',
        aides: ['Si le tas perd les ' + f[2] + ', quelle fraction reste-t-il ?', 'Il reste ' + ({ 4: 'un quart', 3: 'un tiers', 5: 'un cinquième' })[f[1]] + ' du tas. Partage ' + V + ' en ' + f[1] + '.'], expl: 'Il reste ' + ({ 4: 'un quart', 3: 'un tiers', 5: 'un cinquième' })[f[1]] + ' : ' + V + ' ÷ ' + f[1] + ' = ' + k + ' litres.' };
    },
    /* le froid : des nombres négatifs */
    ecart: function (r) {
      var a = -de(r, 2, 11), b = de(r, 3, 14), v = b - a;
      return { q: 'Dehors, il fait ' + moins(a) + N + '°C. Dans la serre, il fait ' + b + N + '°C. Combien de degrés de plus dans la serre ?', fig: ['thermos', { a: a, na: 'Dehors', b: b, nb: 'Serre' }], rep: v, unite: 'degrés',
        aides: ['Compte les degrés de ' + moins(a) + ' jusqu’à ' + b + ', en passant par zéro.', 'De ' + moins(a) + ' à 0, il y a ' + -a + ' degrés. Et de 0 à ' + b + ' ?'], expl: -a + ' degrés pour monter à 0, puis ' + b + ' de plus : ' + -a + ' + ' + b + ' = ' + v + ' degrés.' };
    },
    gel: function (r) {
      var p = un(r, [1, 2]), n = de(r, 3, 6), h = de(r, 19, 22), d = p * n, v = (h + n) % 24; if (!v) return C.gel(r);                     // minuit peut se dire 0 ou 24 : on l'évite
      return { q: 'À ' + h + ' heures, il fait ' + d + N + '°C. La température baisse de ' + p + ' degré' + (p > 1 ? 's' : '') + ' par heure. À quelle heure atteint-elle 0 degré ?', fig: ['thermos', { a: d, na: h + ' heures' }], rep: v, unite: 'heures',
        aides: ['Combien d’heures faut-il pour descendre de ' + d + ' degrés ?', 'Il faut ' + n + ' heures. Avance de ' + n + ' heures à partir de ' + h + ' heures : après 23 heures, on repart à 0 heure.'], expl: d + ' ÷ ' + p + ' = ' + n + ' heures plus tard : à ' + v + ' heure' + (v > 1 ? 's' : '') + '. Vite, couvre les salades !' };
    },
    descente: function (r) {
      var a = de(r, 2, 8), p = un(r, [2, 3]), n = de(r, 4, 6), b = a - p * n; if (b < -13 || b > -3) return C.descente(r);
      return { q: 'Il fait ' + a + N + '°C, et la température baisse de ' + p + ' degrés par heure. La mâche tient bon, mais les épinards souffrent à ' + moins(b) + N + '°C. Dans combien d’heures ?', fig: ['thermos', { a: a, na: 'Maintenant', b: b, nb: 'Danger' }], rep: n, unite: 'heures',
        aides: ['De combien de degrés faut-il descendre entre ' + a + ' et ' + moins(b) + ' ?', 'De ' + a + ' à 0 : ' + a + ' degrés. De 0 à ' + moins(b) + ' : ' + -b + ' degrés. En tout ' + (a - b) + ' degrés, à ' + p + ' par heure.'], expl: a + ' + ' + -b + ' = ' + (a - b) + ' degrés à descendre, et ' + (a - b) + ' ÷ ' + p + ' = ' + n + ' heures.' };
    },
    /* les dates */
    date: function (r) {
      var m = de(r, 2, 7), n = JOURS[m], d = un(r, [18, 21, 25, 28, 30]), j = de(r, Math.max(4, n - d + 2), Math.min(n - 1, n + JOURS[m + 1] - d)), v = j + d - n;
      return { q: 'Tu sèmes des radis le ' + j + ' ' + M[m] + '. Ils sont prêts ' + d + ' jours plus tard. Quel jour ' + mois(m + 1) + ' les récoltes-tu ?', fig: ['mois', { m1: M[m], n1: n, j1: j, m2: M[m + 1], n2: JOURS[m + 1] }], rep: v, unite: M[m + 1], avant: 'le',
        aides: ['Du ' + j + ' au ' + n + ' ' + M[m] + ', combien de jours sont déjà passés ? Le reste se compte en ' + M[m + 1] + '.', 'Il y a ' + (n - j) + ' jour' + (n - j > 1 ? 's' : '') + ' jusqu’à la fin ' + mois(m) + '. Il en reste ' + d + ' − ' + (n - j) + '.'], expl: n + ' − ' + j + ' = ' + (n - j) + ', et ' + d + ' − ' + (n - j) + ' = ' + v + ' : le ' + le(v) + ' ' + M[m + 1] + '.' };
    },
    rebours: function (r) {
      var m = de(r, 3, 8), n = JOURS[m - 1], d = un(r, [20, 24, 28, 30]), j = de(r, 2, Math.min(d - 1, 15)), v = n - (d - j);
      return { q: 'Tu veux des radis pour la fête du ' + j + ' ' + M[m] + '. Ils poussent en ' + d + ' jours. Quel jour ' + mois(m - 1) + ' dois-tu les semer ?', fig: ['mois', { m1: M[m - 1], n1: n, m2: M[m], n2: JOURS[m], j2: j }], rep: v, unite: M[m - 1], avant: 'le',
        aides: ['Recule. Du ' + j + ' ' + M[m] + ' à la fin ' + mois(m - 1) + ', il y a ' + j + ' jours. Combien de jours restent à enlever ?', 'Il reste ' + d + ' − ' + j + ' = ' + (d - j) + ' jours à enlever aux ' + n + ' jours ' + mois(m - 1) + '.'], expl: d + ' − ' + j + ' = ' + (d - j) + ', et ' + n + ' − ' + (d - j) + ' = ' + v + ' : le ' + le(v) + ' ' + M[m - 1] + '.' };
    },
    echelonner: function (r) {
      var m = de(r, 2, 7), n = JOURS[m], d = un(r, [25, 28, 30]), s = un(r, [7, 10, 14]), k = un(r, [2, 3]), j = de(r, 1, 6), v = j + s * (k - 1) + d - n; if (v < 1 || v > JOURS[m + 1]) return C.echelonner(r); var nom = k === 2 ? 'deuxième' : 'troisième';
      return { q: 'Pour en avoir toujours, tu sèmes des radis tous les ' + s + ' jours, à partir du ' + le(j) + ' ' + M[m] + '. Ils poussent en ' + d + ' jours. Quel jour ' + mois(m + 1) + ' récoltes-tu le ' + nom + ' semis ?', fig: ['mois', { m1: M[m], n1: n, j1: j, m2: M[m + 1], n2: JOURS[m + 1] }], rep: v, unite: M[m + 1], avant: 'le',
        aides: ['Le ' + nom + ' semis a lieu ' + s * (k - 1) + ' jours après le premier. Ajoute ensuite les ' + d + ' jours de pousse.', 'Du ' + le(j) + ' ' + M[m] + ', avance de ' + s * (k - 1) + ' + ' + d + ' = ' + (s * (k - 1) + d) + ' jours. ' + M[m].charAt(0).toUpperCase() + M[m].slice(1) + ' en a ' + n + '.'], expl: j + ' + ' + s * (k - 1) + ' + ' + d + ' = ' + (j + s * (k - 1) + d) + ', et ' + (j + s * (k - 1) + d) + ' − ' + n + ' = ' + v + ' : le ' + le(v) + ' ' + M[m + 1] + '.' };
    }
  };
  function probleme(nom, r) { return C[nom](r || Math.random); }

  /* ───────── comparer deux pots : l'expérience n'est honnête que si une seule chose change ───────── */
  var TESTS = {
    eau: { nom: 'l’eau', q: 'Pour savoir si l’eau fait grandir la plante, quels deux pots faut-il comparer ?', avec: 'arrosée', sans: 'sans eau', dessin: 'goutte' },
    lumiere: { nom: 'la lumière', q: 'Pour savoir si la lumière fait grandir la plante, quels deux pots faut-il comparer ?', avec: 'lumière', sans: 'dans le noir', dessin: 'soleil' },
    engrais: { nom: 'le compost', q: 'Pour savoir si le compost fait grandir la plante, quels deux pots faut-il comparer ?', avec: 'compost', sans: 'sans compost', dessin: 'engrais' },
    chaleur: { nom: 'la chaleur', q: 'Pour savoir si la chaleur fait grandir la plante, quels deux pots faut-il comparer ?', avec: 'au chaud', sans: 'au froid', dessin: 'thermometre' }
  }, CLES = Object.keys(TESTS);
  function differences(a, b) { return CLES.filter(function (f) { return a[f] !== b[f]; }); }
  function paires(f, pots) { var s = []; pots.forEach(function (a, i) { pots.forEach(function (b, j) { var d = differences(a, b); if (j > i && d.length === 1 && d[0] === f) s.push([i, j]); }); }); return s; }
  // quatre pots : une seule paire ne change que le facteur étudié, et une autre paire au moins ne change qu'une autre chose (le piège)
  function tirerPots(f, r) {
    r = r || Math.random;
    for (;;) {
      var pots = [0, 0, 0, 0].map(function () { var p = {}; CLES.forEach(function (k) { p[k] = r() < .55 ? 1 : 0; }); return p; }), i, j, ok = true, piege = 0;
      for (i = 0; i < 4; i++) for (j = i + 1; j < 4; j++) { var d = differences(pots[i], pots[j]); if (!d.length) ok = false; if (d.length === 1 && d[0] !== f) piege++; }
      if (ok && piege && paires(f, pots).length === 1) return pots;
    }
  }
  function aideComparer(f, a, b) {
    var d = differences(a, b);
    if (d.indexOf(f) < 0) return 'Ces deux pots sont pareils pour ' + TESTS[f].nom + ' : on n’apprendra rien sur ' + TESTS[f].nom + '.';
    return 'Entre ces deux pots, ' + d.map(function (k) { return TESTS[k].nom; }).join(' et ').replace(/ et (?=.* et )/g, ', ') + ' changent en même temps. Si l’une pousse mieux, on ne saura pas pourquoi !';
  }

  /* ───────── la rotation : quatre familles se suivent, d'année en année, dans chaque carré ───────── */
  var FAMILLES = [
    { id: 'haricot', nom: 'Haricots', role: 'Les haricots et les pois enrichissent la terre en azote.' },
    { id: 'salade', nom: 'Feuilles', role: 'Les feuilles adorent l’azote laissé par les haricots.' },
    { id: 'tomate', nom: 'Fruits', role: 'Les légumes-fruits viennent ensuite.' },
    { id: 'carotte', nom: 'Racines', role: 'Les racines se contentent de peu : elles finissent.' }
  ];
  // Rend la grille [année][carré] et les quatre cases données d'avance : une par carré, chacune une année différente.
  function rotation(r) {
    r = r || Math.random; var dep = melange(r, [0, 1, 2, 3]), an = melange(r, [0, 1, 2, 3]);
    return { grille: [0, 1, 2, 3].map(function (a) { return dep.map(function (d) { return (d + a) % 4; }); }), donnees: an };
  }

  /* ───────── les plans : placer six légumes dans six carrés, en suivant toutes les règles ───────── */
  // Les carrés 0, 1, 2 sont au nord (en haut), 3, 4, 5 au sud. Règles : dans (carrés permis), cote (se touchent par un côté), loin (ne se touchent pas).
  var PLANS = {
    milpa: { legumes: ['mais', 'haricot', 'citrouille', 'salade', 'tomate', 'pommeDeTerre'], regles: [
      { r: ['dans', 'mais', [0, 1, 2]], t: 'Maïs au nord : il est haut, il ferait de l’ombre.' }, { r: ['cote', 'haricot', 'mais'], t: 'Haricot à côté du maïs : il grimpe dessus.' }, { r: ['cote', 'citrouille', 'mais'], t: 'Citrouille à côté du maïs : elle couvre le sol.' },
      { r: ['cote', 'salade', 'mais'], t: 'Salade à côté du maïs : son ombre la garde fraîche.' }, { r: ['cote', 'tomate', 'haricot'], t: 'Tomate à côté du haricot, qui enrichit la terre.' }, { r: ['loin', 'tomate', 'pommeDeTerre'], t: 'Tomate et pomme de terre séparées : mêmes maladies.' }] },
    robinet: { robinet: true, legumes: ['artichaut', 'salade', 'carotte', 'poireau', 'radis', 'tournesol'], regles: [
      { r: ['dans', 'tournesol', [0, 1, 2]], t: 'Tournesol au nord : il est très haut.' }, { r: ['dans', 'salade', [0, 3]], t: 'Salade près du robinet : elle a souvent soif.' }, { r: ['dans', 'artichaut', [0, 2, 3, 5]], t: 'Artichaut dans un coin : il y reste des années.' },
      { r: ['cote', 'carotte', 'poireau'], t: 'Carotte à côté du poireau : leurs odeurs gênent les mouches.' }, { r: ['cote', 'carotte', 'radis'], t: 'Carotte à côté du radis, récolté bien avant elle.' }, { r: ['loin', 'artichaut', 'tournesol'], t: 'Artichaut et tournesol séparés : ce sont deux géants.' }] }
  };
  function voisins(a, b) { return Math.abs(a % 3 - b % 3) + Math.abs(Math.floor(a / 3) - Math.floor(b / 3)) === 1; }
  function respecte(regle, place) {             // place : { légume: carré }
    var r = regle.r, a = place[r[1]];
    return r[0] === 'dans' ? r[2].indexOf(a) >= 0 : r[0] === 'cote' ? voisins(a, place[r[2]]) : !voisins(a, place[r[2]]);
  }

  /* ───────── les missions ───────── */
  var M9 = [
    { id: 'p9-germe', saison: 'printemps', type: 'calculs', titre: 'Combien vont germer ?', recolte: 'betterave', problemes: ['levee', 'taux', 'besoin'], bravo: 'Tu sais prévoir une levée en pourcentages : fini les semis trop maigres ou trop serrés !' },
    { id: 'p9-comparer', saison: 'printemps', type: 'comparer', titre: 'Une expérience honnête', recolte: 'haricot', tests: ['eau', 'engrais', 'lumiere'], bravo: 'Une seule chose change, tout le reste est pareil : c’est la règle d’or des scientifiques.' },
    { id: 'p9-photo', saison: 'printemps', type: 'photo', titre: 'L’usine des feuilles', recolte: 'epinard', bacs: 'photo', question: 'Pendant la journée, {le} : la plante s’en sert, ou elle en produit ?',
      objets: [
        { id: 'goutte', bac: 'prend', dit: 'L’eau monte des racines jusqu’aux feuilles.' },
        { id: 'sucre', bac: 'fabrique', dit: 'Dans la feuille, l’eau et le dioxyde de carbone deviennent du sucre : c’est la nourriture de la plante.' },
        { id: 'co2', bac: 'prend', aide: 'C’est un gaz de l’air, celui que nous rejetons en respirant. Les feuilles l’attirent par de minuscules ouvertures.', dit: 'Ce gaz de l’air entre dans la feuille par de minuscules ouvertures.' },
        { id: 'oxygene', bac: 'fabrique', aide: 'C’est le gaz que nous respirons. La plante en rejette beaucoup quand il fait jour.', dit: 'À la lumière, la plante rejette de l’oxygène, le gaz que nous respirons.' },
        { id: 'soleil', bac: 'prend', dit: 'La lumière donne l’énergie. Sans elle, l’usine s’arrête.' }],
      quiz: { tire: 3, questions: [
        { q: 'Comment s’appelle cette fabrication du sucre grâce à la lumière ?', dessin: 'feuille', choix: [{ t: 'La photosynthèse', bon: 1 }, { t: 'La pollinisation', aide: 'La pollinisation, c’est le voyage du pollen. Cherche un mot avec « photo », qui veut dire lumière.' }, { t: 'La germination', aide: 'La germination, c’est le réveil de la graine. Cherche un mot avec « photo », qui veut dire lumière.' }], expl: '« Photo » veut dire lumière, et « synthèse », fabriquer en assemblant.' },
        { q: 'La nuit, une plante verte respire. Que fait-elle avec l’oxygène ?', dessin: 'lune', choix: [{ t: 'Elle en consomme un peu', bon: 1 }, { t: 'Elle en fabrique encore plus', aide: 'Pour en fabriquer, il faut de la lumière. Et la nuit ?' }, { t: 'Elle le transforme en eau de pluie', aide: 'La pluie vient des nuages. Pense à ce que fait un être vivant qui respire.' }], expl: 'Une plante respire jour et nuit, comme nous. Mais le jour, elle rejette bien plus d’oxygène qu’elle n’en consomme.' },
        { q: 'Un arbre de 200 kilos est né d’une graine de 1 gramme. D’où vient surtout la matière de son bois sec ?', dessin: 'co2', choix: [{ t: 'Du dioxyde de carbone de l’air', bon: 1 }, { t: 'De la terre avalée par les racines', aide: 'Alors, il y aurait un énorme trou autour de chaque arbre ! Les racines ne prennent que de l’eau et très peu de sels minéraux.' }, { t: 'Des réserves de la graine', aide: 'La graine ne pèse que 1 gramme : ses réserves servent juste à démarrer.' }], expl: 'Étonnant : le bois est surtout fait avec le carbone d’un gaz invisible, et avec de l’eau.' },
        { q: 'Tu couvres une feuille avec du papier noir pendant une semaine. Que va-t-il lui arriver ?', dessin: 'feuille', choix: [{ t: 'Elle va pâlir et s’affaiblir', bon: 1 }, { t: 'Elle va devenir plus verte', aide: 'Le vert sert à capter la lumière. À quoi bon, sans lumière ?' }, { t: 'Elle va se transformer en fleur', aide: 'Une feuille ne devient pas une fleur. Souviens-toi de la plante laissée dans le noir.' }], expl: 'Sans lumière, plus de sucre : la feuille perd son vert et finit par tomber.' }] },
      bravo: 'Eau, air et lumière d’un côté ; sucre et oxygène de l’autre : tu connais le secret des feuilles.' },
    { id: 'p9-pucerons', saison: 'printemps', type: 'calculs', titre: 'L’invasion des pucerons', recolte: 'puceron', problemes: ['colonie', 'chasse', 'equilibre'], bravo: 'Naissances d’un côté, prédateurs de l’autre : tu sais calculer l’équilibre d’un jardin.' },

    { id: 'e9-chaine', saison: 'ete', type: 'chaine', titre: 'La chaîne alimentaire', recolte: 'mesange', consigne: 'Construis la chaîne alimentaire : chacun est mangé par le suivant. Qui est au début ?',
      cartes: [{ img: ['dessin', 'feuille'], nom: 'la feuille de chou' }, { img: ['dessin', 'chenille'], nom: 'la chenille' }, { img: ['dessin', 'mesange'], nom: 'la mésange' }, { img: ['dessin', 'epervier'], nom: 'l’épervier' }],
      aides: ['Une chaîne commence toujours par un végétal, qui fabrique sa nourriture tout seul.', 'Cherche qui mange les feuilles.', 'Cherche qui mange les chenilles.', 'Au bout de la chaîne : un rapace, qui chasse les petits oiseaux.'],
      complet: 'La feuille nourrit la chenille, qui nourrit la mésange, qui nourrit l’épervier.',
      quiz: { tire: 3, questions: [
        { q: 'Un hiver très froid : les mésanges disparaissent du jardin. Que se passe-t-il ensuite ?', dessin: 'chenille', choix: [{ t: 'Plus de chenilles, et des choux plus abîmés', bon: 1 }, { t: 'Moins de chenilles, et de plus beaux choux', aide: 'Qui mangeait les chenilles ? Sans ce chasseur, sont-elles plus nombreuses ou moins nombreuses ?' }, { t: 'Rien du tout pour les choux', aide: 'Dans une chaîne, tout se tient. Suis la chaîne : sans mésanges, que deviennent les chenilles ?' }], expl: 'Moins de mésanges, donc plus de chenilles, donc moins de feuilles. Un maillon change, et toute la chaîne bouge.' },
        { q: 'On vaporise un poison qui tue tous les insectes. Pourquoi les mésanges risquent-elles de partir ?', dessin: 'mesange', choix: [{ t: 'Elles n’ont plus assez à manger', bon: 1 }, { t: 'Elles n’aiment pas le silence', aide: 'Pense à ce que mangent leurs petits au printemps.' }, { t: 'Leurs plumes changent de couleur', aide: 'La couleur ne change pas. Pense à ce que mangent leurs petits au printemps.' }], expl: 'En tuant les insectes, on affame ceux qui s’en nourrissent… et on perd des alliés du jardin.' },
        { q: 'Dans une chaîne alimentaire, quel est le rôle de la plante ?', dessin: 'feuille', choix: [{ t: 'Producteur', bon: 1 }, { t: 'Prédateur', aide: 'Un prédateur chasse d’autres animaux. Une feuille de chou chasse-t-elle ?' }, { t: 'Décomposeur', aide: 'Un décomposeur transforme les restes, comme le ver de terre. La feuille, elle, fabrique du sucre.' }], expl: 'La plante produit sa propre nourriture avec la lumière : toute la chaîne en dépend.' },
        { q: 'Pourquoi y a-t-il beaucoup de chenilles et très peu d’éperviers ?', dessin: 'epervier', choix: [{ t: 'Il faut beaucoup de proies pour nourrir un seul chasseur', bon: 1 }, { t: 'Les éperviers sont trop lourds pour voler', aide: 'Au contraire, ils volent très bien. Combien de mésanges un épervier mange-t-il dans l’année ?' }, { t: 'Les chenilles chassent les éperviers', aide: 'Relis la chaîne dans le bon sens : qui mange qui ?' }], expl: 'À chaque maillon, une grande partie de l’énergie se perd : il faut des milliers de chenilles pour quelques rapaces.' }] },
      bravo: 'Producteur, puis mangeurs de plantes, puis chasseurs : tu sais lire une chaîne alimentaire.' },
    { id: 'e9-eau', saison: 'ete', type: 'calculs', titre: 'L’eau du potager', recolte: 'escargot', problemes: ['pluie', 'arrosoirs', 'citerne'], bravo: 'Aire, pluie, arrosoirs, cuve : pas une goutte ne se perd avec toi !' },
    { id: 'e9-vols', saison: 'ete', type: 'butinage', titre: 'L’abeille championne', recolte: 'abeille', jardin: 'concours', vols: 13,
      consigne: 'Quatre espèces sont mélangées, et l’abeille n’a que 13 vols ! Réfléchis à l’ordre : chaque fleur attend le pollen de son espèce.',
      bravo: 'Une espèce après l’autre, sans vol perdu : les vraies abeilles font pareil, elles restent fidèles à une sorte de fleur.' },
    { id: 'e9-courbes', saison: 'ete', type: 'calculs', titre: 'Les courbes de croissance', recolte: 'asperge', problemes: ['lecture', 'depasse', 'vitesse'], bravo: 'Plus la courbe monte raide, plus la plante grandit vite : tu lis un graphique comme un chercheur.' },

    { id: 'a9-rotation', saison: 'automne', type: 'rotation', titre: 'La rotation des cultures', recolte: 'chouFleur', rotation: true,
      quiz: { tire: 2, questions: [
        { q: 'Pourquoi ne pas cultiver la même plante au même endroit chaque année ?', dessin: 'terre', choix: [{ t: 'La terre s’épuise et les maladies s’installent', bon: 1 }, { t: 'La plante s’ennuie', aide: 'Les plantes ne s’ennuient pas ! Pense à ce qu’elles prennent dans la terre, et aux maladies qui y restent.' }, { t: 'Le soleil change de côté', aide: 'Le soleil se lève toujours à l’est. Pense à ce que la plante prend dans la terre.' }], expl: 'Chaque famille prend des choses différentes, et ses maladies restent dans le sol. En changeant de place, on les déjoue.' },
        { q: 'Comment les haricots enrichissent-ils la terre ?', dessin: 'haricot', choix: [{ t: 'Avec des bactéries, dans leurs racines, qui captent l’azote de l’air', bon: 1 }, { t: 'En laissant tomber de la pluie sucrée', aide: 'Il n’y a pas de pluie sucrée ! Cherche du côté des racines.' }, { t: 'En éclairant le sol la nuit', aide: 'Les haricots ne brillent pas. Cherche du côté des racines.' }], expl: 'Dans de petites boules sur leurs racines vivent des bactéries qui changent l’azote de l’air en engrais.' },
        { q: 'Une rotation dure 4 ans. En 2026, il y a des haricots dans le carré 1. Quand y reviendront-ils ?', dessin: 'haricot', choix: [{ t: 'En 2030', bon: 1 }, { t: 'En 2029', aide: 'Écris les quatre familles : 2026, 2027, 2028, 2029. Et ensuite ?' }, { t: 'En 2027', aide: 'En 2027, ce sont les feuilles. Continue le tour des quatre familles.' }], expl: '2026 haricots, 2027 feuilles, 2028 fruits, 2029 racines, et 2030 : de nouveau les haricots.' }] },
      bravo: 'Haricots, feuilles, fruits, racines : ta terre se repose et se nourrit pendant quatre ans.' },
    { id: 'a9-rang', saison: 'automne', type: 'calculs', titre: 'Planter l’ail au cordeau', recolte: 'ail', problemes: ['rang', 'longueur', 'recolte'], bravo: 'Un plant de plus que d’écarts : ce piège n’en est plus un pour toi.' },
    { id: 'a9-compost', saison: 'automne', type: 'recette', titre: 'La recette du compost', recolte: 'verDeTerre', bacs: 'recette', question: '{Le} : dans quel seau ?',
      objets: [
        { id: 'epluchures', bac: 'matVerte', dit: 'Les épluchures sont fraîches et humides : elles apportent de l’azote.' },
        { id: 'feuillesMortes', bac: 'matBrune', dit: 'Les feuilles mortes sont sèches : elles apportent du carbone et laissent passer l’air.' },
        { id: 'tonte', bac: 'matVerte', dit: 'L’herbe coupée est pleine d’eau. Seule, elle se tasse et sent mauvais : il faut la mélanger.' },
        { id: 'carton', bac: 'matBrune', aide: 'Le carton est fabriqué avec du bois. Et il est bien sec.', dit: 'Le carton brun, sans encre ni ruban collant, vient du bois.' },
        { id: 'marcCafe', bac: 'matVerte', aide: 'Attention à sa couleur, elle te trompe ! Il est humide et plein d’azote.', dit: 'Piège ! Malgré sa couleur, le marc de café est humide et riche en azote, comme les épluchures.' },
        { id: 'paille', bac: 'matBrune', aide: 'Ce sont des tiges de blé, laissées à sécher.', dit: 'La paille, ce sont des tiges sèches : elle aère le tas.' }],
      problemes: ['seaux', 'tasse'], bravo: 'De l’humide et du sec, bien mélangés, avec de l’air : la recette d’un compost qui sent bon la forêt.' },
    { id: 'a9-voyage', saison: 'automne', type: 'voyage', titre: 'Les graines voyageuses', recolte: 'cerise', bacs: 'voyage', question: '{Le} : comment ses graines voyagent-elles ?',
      objets: [
        { id: 'pissenlit', bac: 'parVent', q: 'Le pissenlit : comment ses graines voyagent-elles ?', dit: 'Chaque graine de pissenlit pend sous un petit parachute de poils.' },
        { id: 'bardane', bac: 'parBetes', q: 'La bardane : comment ses graines voyagent-elles ?', aide: 'Regarde ses petits crochets. À quoi peuvent-ils s’attraper ?', dit: 'Ses crochets s’agrippent aux poils des bêtes. Ils ont donné l’idée du velcro !' },
        { id: 'coco', bac: 'parEau', q: 'La noix de coco : comment voyage-t-elle ?', aide: 'Le cocotier pousse au bord des plages, et son gros fruit est plein d’air et de fibres.', dit: 'La noix de coco flotte des semaines sur la mer, puis germe sur une autre plage.' },
        { id: 'erable', bac: 'parVent', q: 'L’érable : comment ses graines voyagent-elles ?', aide: 'Regarde sa forme : elle tourne en tombant, comme une hélice.', dit: 'Les graines d’érable ont une aile : elles tournent comme un hélicoptère.' },
        { id: 'gland', bac: 'parBetes', q: 'Le gland du chêne : comment voyage-t-il ?', aide: 'Il est trop lourd pour s’envoler. Mais un oiseau, le geai, en cache pour l’hiver.', dit: 'Le geai et l’écureuil enterrent des glands… et en oublient. Un chêne pousse !' },
        { id: 'nenuphar', bac: 'parEau', q: 'Le nénuphar : comment ses graines voyagent-elles ?', dit: 'Les graines du nénuphar flottent quelques jours, puis coulent et germent dans la vase.' },
        { id: 'cerise', bac: 'parBetes', q: 'Les cerises : comment leurs graines voyagent-elles ?', aide: 'Elles sont rouges et sucrées : cela attire les gourmands.', dit: 'L’oiseau mange la cerise et laisse tomber le noyau plus loin.' }],
      quiz: { tire: 2, questions: [
        { q: 'Pourquoi une plante a-t-elle intérêt à envoyer ses graines au loin ?', dessin: 'graine', choix: [{ t: 'Pour qu’elles ne manquent ni de lumière ni d’eau à côté d’elle', bon: 1 }, { t: 'Pour que la plante devienne plus légère', aide: 'Son poids ne la gêne pas. Imagine cent graines qui germent toutes au pied de leur mère.' }, { t: 'Pour cacher ses graines des jardiniers', aide: 'La plante ne pense pas au jardinier. Imagine cent graines qui germent toutes au même endroit.' }], expl: 'Au pied de leur mère, les jeunes plantes se disputeraient la lumière, l’eau et la place.' },
        { q: 'Un fruit est rouge, sucré, avec un noyau dur. Qu’est-ce que cela fait gagner à l’arbre ?', dessin: 'cerise', choix: [{ t: 'Un oiseau l’emporte et sème le noyau', bon: 1 }, { t: 'Le vent le fait planer très loin', aide: 'Une cerise est bien trop lourde pour planer. Qui aime le rouge et le sucré ?' }, { t: 'Le noyau nourrit les racines de l’arbre', aide: 'Le noyau contient la graine. Où doit-elle aller pour faire un nouvel arbre ?' }], expl: 'Le sucre est le prix du voyage : l’animal se régale, et la graine change de place.' },
        { q: 'Tu trouves une graine très légère, avec deux ailes. Où l’arbre a-t-il intérêt à la porter ?', dessin: 'erable', choix: [{ t: 'Tout en haut de ses branches', bon: 1 }, { t: 'Au ras du sol', aide: 'Où le vent souffle-t-il le plus fort ? Et d’où peut-on planer le plus loin ?' }, { t: 'Sous la terre', aide: 'Sous la terre, les ailes ne servent à rien ! D’où peut-on planer le plus loin ?' }], expl: 'Plus elle part de haut, plus elle tombe longtemps, et plus le vent peut l’emporter loin.' }] },
      bravo: 'Parachute, hélice, crochets, bateau ou friandise : chaque graine a son moyen de transport.' },

    { id: 'h9-plan', saison: 'hiver', type: 'plan', titre: 'Le plan du potager', recolte: 'oignon', plans: ['milpa', 'robinet'], bravo: 'Toutes les règles respectées en même temps : au printemps, il ne restera plus qu’à planter !' },
    { id: 'h9-serre', saison: 'hiver', type: 'calculs', titre: 'La serre et le gel', recolte: 'mache', problemes: ['ecart', 'descente', 'gel'], bravo: 'Même sous zéro, tu gardes la tête froide : tu sais compter avec les températures négatives.' },
    { id: 'h9-dates', saison: 'hiver', type: 'calculs', titre: 'Jour après jour', recolte: 'artichaut', problemes: ['date', 'rebours', 'echelonner'], bravo: 'Ton carnet de semis est prêt, au jour près, dans un sens comme dans l’autre.' },
    { id: 'h9-conseil', saison: 'hiver', type: 'conseil', titre: 'Le grand conseil', recolte: 'crapaud',
      coches: [
        { q: 'On veut un jardin riche en vie, sans poison. Que faire ? Trouve les 3 bonnes réponses.', options: [
          { id: 'tas', nom: 'Laisser un tas de feuilles', dessin: 'feuillesMortes', bon: 1, aide: 'Il manque quelque chose. Où le hérisson et la coccinelle passeront-ils l’hiver ?' },
          { id: 'fleurs', nom: 'Semer des fleurs', dessin: 'tournesol', bon: 1, aide: 'Il manque quelque chose. De quoi se nourrissent les abeilles ?' },
          { id: 'compost', nom: 'Nourrir la terre de compost', dessin: 'compost3', bon: 1, aide: 'Il manque quelque chose. Qu’est-ce qui nourrit les vers de terre ?' },
          { id: 'limaces', nom: 'Tuer toutes les limaces', dessin: 'limace', aide: 'Plus une seule limace ? Alors, que mangeraient le hérisson et le crapaud ? On en protège les salades, on ne les extermine pas.' }],
          fin: 'Un abri, des fleurs, une terre nourrie : les alliés du jardin s’installent, et l’équilibre se fait.' },
        { q: 'Mes tomates jaunissent. Pour trouver la cause, que ferait un scientifique ? Trouve les 2 bonnes réponses.', options: [
          { id: 'une', nom: 'Changer une seule chose à la fois', dessin: 'arrosoir', bon: 1, aide: 'Il manque quelque chose. Souviens-toi de l’expérience honnête.' },
          { id: 'temoin', nom: 'Garder un plant sans rien changer', dessin: 'tomate', bon: 1, aide: 'Il manque quelque chose. À quoi comparer, si on change tous les plants ?' },
          { id: 'tout', nom: 'Tout changer d’un coup', dessin: 'engrais', aide: 'Si elles vont mieux, on ne saura pas grâce à quoi !' },
          { id: 'deviner', nom: 'Croire la première idée', dessin: 'rougeGorge', aide: 'Une idée est un bon départ, mais il faut la vérifier.' }],
          fin: 'Une seule chose change, et un plant témoin sert de comparaison : la vraie cause finit par se montrer.' }],
      quiz: { tire: 2, questions: [
        { q: 'On paille la terre : on la couvre de paille ou de feuilles. Quel est l’effet en été ?', dessin: 'paille', choix: [{ t: 'La terre garde mieux son eau', bon: 1 }, { t: 'La terre sèche plus vite', aide: 'La paille fait de l’ombre au sol. L’eau s’évapore-t-elle plus vite ou moins vite à l’ombre ?' }, { t: 'Les racines montent dans la paille', aide: 'Les racines cherchent la terre humide. Pense plutôt à l’ombre que fait la paille.' }], expl: 'À l’ombre de la paille, l’eau s’évapore moins : on arrose moins souvent. Et les vers de terre l’apprécient.' },
        { q: 'Une graine gardée dans un sachet sec ne germe pas pendant des années. Pourquoi ?', dessin: 'graine', choix: [{ t: 'Elle vit au ralenti et attend l’eau', bon: 1 }, { t: 'Elle est morte', aide: 'Si elle était morte, elle ne germerait plus jamais. Or, dès qu’on la mouille…' }, { t: 'Elle attend la lumière', aide: 'Souviens-toi de l’expérience : la graine de haricot germe même dans le noir. Que lui manque-t-il dans son sachet ?' }], expl: 'La graine dort : elle respire à peine. L’eau la réveille, s’il fait assez chaud.' },
        { q: 'En janvier, les tomates du magasin viennent souvent d’une serre chauffée. Quel choix demande le moins d’énergie ?', dessin: 'poireau', choix: [{ t: 'Des légumes de saison, comme le poireau', bon: 1 }, { t: 'Des tomates de serre toute l’année', aide: 'Pour avoir chaud en janvier, la serre doit être chauffée. Que pousse-t-il dehors en hiver ?' }, { t: 'Des fraises venues en avion', aide: 'Un avion brûle beaucoup de carburant. Que pousse-t-il ici, dehors, en hiver ?' }], expl: 'Le poireau, la mâche ou le chou poussent dehors en hiver : pas besoin de chauffage.' }] },
      bravo: 'Tu observes, tu compares, tu calcules et tu protèges la vie du sol : te voilà maître du potager !' }
  ];
  P.MISSIONS[9] = M9; P.ANCIENNES[9] = {};
  // le niveau de chaque mission, dans l'ordre du jardin (8,8 : début du CE2 ; 13,3 : fin du primaire et au-delà)
  P.NIVEAUX = { 4: [3, 3.2, 3.4, 3.6, 3.8, 4, 4.2, 4.4, 4.6, 4.8, 5, 5.1, 5.2, 5.4, 5.5, 5.7], 7: [6, 6.2, 6.4, 6.6, 6.8, 7, 7.1, 7.3, 7.5, 7.6, 7.8, 8, 8.2, 8.4, 8.5, 8.7], 9: [8.8, 9.1, 9.4, 9.7, 10, 10.3, 10.6, 10.9, 11.2, 11.5, 11.8, 12.1, 12.4, 12.7, 13, 13.3] };
  Object.assign(P, { PROBLEMES: C, probleme: probleme, TESTS: TESTS, differences: differences, paires: paires, tirerPots: tirerPots, aideComparer: aideComparer, FAMILLES: FAMILLES, rotation: rotation, PLANS: PLANS, respecte: respecte, voisins: voisins });
  if (typeof module !== 'undefined' && module.exports) module.exports = P;
})(typeof window !== 'undefined' ? window : this);
