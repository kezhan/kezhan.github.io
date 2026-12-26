// La ferme des quatre saisons, la série difficile : neuf missions où l'on calcule, compare et raisonne comme une vraie fermière.
//   manche à calculer : { type:'calcul', texte, sujet:{ fiche | champ | tableau | barres }, bon (nombre), unite, pieges:{ nombre: aide }, aide, fait, d (données, pour verifier.js) }
// Les autres manches (choix, tri) sont celles de missions.js. Nombres réels : 7 tonnes de blé par hectare, 25 litres de lait par vache et par jour,
// 10 litres de lait pour 1 kg de comté, 20 litres pour 1 kg de beurre, 75 kg de farine blanche pour 100 kg de blé.
(function (racine) {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, MI = noeud ? require('./missions.js') : racine.Missions;
  function au(n) { return Math.floor(Math.random() * n); }
  function entre(a, b) { return a + au(b - a + 1); }
  function un(l) { return l[au(l.length)]; }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  // les milliers sont séparés par une espace insécable, comme à l'école
  function nb(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0'); }
  function f(icone, nom, valeur) { return [icone, nom, valeur]; }
  function calcul(d, texte, sujet, bon, unite, fait, aide, pieges) {
    var p = {}; (pieges || []).forEach(function (x) { if (x[0] !== bon && !p[x[0]]) p[x[0]] = x[1]; });
    return { type: 'calcul', d: d, texte: texte, sujet: sujet, bon: bon, unite: unite, fait: fait, aide: aide, pieges: p };
  }
  function q(texte, sujet, bon, faux, fait, aide) { return { type: 'choix', texte: texte, sujet: sujet, bon: bon, faux: faux, fait: fait, aide: aide, n: faux.length + 1, sansNom: true }; }

  /* ───────── 1. Quelle partie de la plante ? ───────── */
  function plante(id, bon, fait) { return { type: 'tri', id: id, bon: bon, fait: fait, mot: MI.NOMS[id], texte: 'Quelle partie de la plante mange-t-on ?' }; }
  var PARTIES = [
    plante('carotte', 'racine', 'La carotte est une grosse racine, pleine de réserves.'), plante('radis', 'racine', 'Le radis rose est une racine gonflée, avec le bas de la tige.'), plante('betterave', 'racine', 'La betterave garde son sucre dans sa racine.'),
    plante('salade', 'feuille', 'De la salade, on mange les feuilles.'), plante('chou', 'feuille', 'Le chou est une boule de feuilles serrées.'), plante('poireau', 'feuille', 'Le blanc du poireau, ce sont des feuilles enroulées, gardées à l’abri de la lumière.'), plante('endive', 'feuille', 'L’endive est un bourgeon de feuilles pâles, poussées dans le noir.'),
    plante('tomate', 'fruit', 'Pour le botaniste, la tomate est un fruit : elle vient de la fleur et contient des graines.'), plante('citrouille', 'fruit', 'La citrouille vient de la fleur et contient des graines : c’est un fruit.'), plante('melon', 'fruit', 'Le melon vient de la fleur et contient des graines : c’est un fruit.'), plante('poire', 'fruit', 'La poire vient de la fleur du poirier et contient des pépins : c’est un fruit.'),
    plante('petitspois', 'graine', 'Les petits pois sont les graines rangées dans la gousse.'), plante('ble', 'graine', 'On moud les grains du blé : ce sont ses graines.'), plante('mais', 'graine', 'Chaque grain de l’épi de maïs est une graine.'), plante('tournesol', 'graine', 'On presse les graines du tournesol pour faire de l’huile.')
  ];
  var BACS = [{ id: 'racine', nom: 'la racine', icone: 'carotte' }, { id: 'feuille', nom: 'les feuilles', icone: 'salade' }, { id: 'fruit', nom: 'le fruit', icone: 'pomme' }, { id: 'graine', nom: 'la graine', icone: 'grains' }];
  var P_PARTIES = { racine: 'Cette partie pousse sous la terre et boit l’eau du sol.', feuille: 'Cette partie est plate et mince : elle capte la lumière.', fruit: 'Cette partie vient de la fleur. Coupe-la en deux : elle contient des pépins.', graine: 'Cette partie, semée en terre, donnerait une nouvelle plante.' };

  /* ───────── 2. Le verger ───────── */
  var VERGER = {
    rangs: function () {
      var r = entre(6, 14), a = entre(12, 25), v = entre(3, 9), bon = r * a - v;
      return calcul({ k: 'rangs', r: r, a: a, v: v }, 'Combien de pommiers sont encore debout dans le verger ?', { fiche: [f('pomme', 'rangées', r), f('arbre_ete', 'pommiers par rangée', a), f('arbre_hiver', 'pommiers tombés', v)] }, bon, 'pommiers',
        r + ' × ' + a + ' = ' + nb(r * a) + ', puis ' + nb(r * a) + ' − ' + v + ' = ' + nb(bon) + ' pommiers.', 'Compte d’abord tous les pommiers plantés, puis enlève ceux qui sont tombés.',
        [[r * a, 'C’est le nombre de pommiers plantés. Certains sont tombés !'], [r * (a - v), 'Les pommiers sont tombés dans tout le verger, pas dans chaque rangée.'], [r + a - v, 'Il y a le même nombre d’arbres dans chaque rangée : c’est une multiplication.']]);
    },
    caisses: function () {
      var n, k; do { n = entre(8, 24); k = un([20, 25, 30, 40, 45]); } while (n * k % 20); var bon = n * k / 20;
      return calcul({ k: 'caisses', n: n, p: k, c: 20 }, 'Combien de caisses faut-il pour ranger toutes les pommes ?', { fiche: [f('arbre_automne', 'pommiers', n), f('pomme', 'par pommier', k + ' kg'), f('outils', 'dans une caisse', '20 kg')] }, bon, 'caisses',
        n + ' × ' + k + ' = ' + nb(n * k) + ' kg de pommes. ' + nb(n * k) + ' ÷ 20 = ' + bon + ' caisses.', 'Calcule d’abord la masse de toutes les pommes, puis partage-la en caisses de 20 kg.', [[n * k, 'C’est la masse des pommes, en kilos. On demande le nombre de caisses.']]);
    },
    sachets: function () {
      var s = entre(6, 9), bon = entre(23, 58), reste = entre(1, s - 1), n = s * bon + reste;
      return calcul({ k: 'sachets', n: n, s: s }, 'Combien de sachets pleins peut-on préparer ?', { fiche: [f('poire', 'poires', n), f('poire', 'dans un sachet', s)] }, bon, 'sachets',
        s + ' × ' + bon + ' = ' + s * bon + ' : on remplit ' + bon + ' sachets, et il reste ' + reste + (reste > 1 ? ' poires.' : ' poire.'), 'Cherche combien de fois ' + s + ' tient dans ' + n + '. Un sachet pas tout à fait plein ne compte pas.', [[bon + 1, 'Le dernier sachet n’est pas plein : on ne le compte pas.']]);
    },
    oeufs: function () {
      var p, o, j; do { p = entre(8, 30); o = 5; j = un([2, 3, 4]); } while (p * o * j % 6); var bon = p * o * j / 6;
      return calcul({ k: 'oeufs', p: p, o: o, s: j, b: 6 }, 'Chaque poule pond ' + o + ' œufs par semaine. Combien de boîtes remplit-on en ' + j + ' semaines ?', { fiche: [f('poule', 'poules', p), f('oeuf', 'œufs dans une boîte', 6)] }, bon, 'boîtes',
        p + ' × ' + o + ' × ' + j + ' = ' + p * o * j + ' œufs, et ' + p * o * j + ' ÷ 6 = ' + bon + ' boîtes.', 'Trouve d’abord tous les œufs pondus pendant ces semaines. Ensuite, fais des boîtes de 6.', [[p * o * j, 'C’est le nombre d’œufs. On demande le nombre de boîtes.'], [p * o / 6, 'Tu as compté une seule semaine.']]);
    }
  };

  /* ───────── 3. L'enclos : périmètre et aire ───────── */
  function cotes() { var L = entre(12, 40), l; do { l = entre(6, L - 3); } while (l % 5 === 0 && L % 5 !== 0 && au(2)); return [L, l]; }
  var ENCLOS = {
    cloture: function () {
      var c = cotes(), p = un([3, 4, 5]), t = 2 * (c[0] + c[1]), bon = t - p;
      return calcul({ k: 'cloture', L: c[0], l: c[1], p: p }, 'Combien de mètres de clôture faut-il, sans compter le portail ?', { champ: { L: c[0], l: c[1], portail: p, animal: 'mouton' } }, bon, 'm',
        'Le tour mesure 2 × (' + c[0] + ' + ' + c[1] + ') = ' + t + ' m. On enlève le portail : ' + t + ' − ' + p + ' = ' + bon + ' m.', 'Fais le tour de l’enclos : il a quatre côtés. Puis enlève la largeur du portail.',
        [[t, 'C’est tout le tour. Mais au portail, il n’y a pas de clôture.'], [c[0] * c[1], 'Ça, c’est l’aire du pré. La clôture suit le tour.'], [c[0] + c[1] - p, 'Tu n’as compté que deux côtés. Un enclos en a quatre.']]);
    },
    aire: function () {
      var c = cotes(), bon = c[0] * c[1];
      return calcul({ k: 'aire', L: c[0], l: c[1] }, 'On sème de l’herbe partout dans ce pré. Quelle est son aire ?', { champ: { L: c[0], l: c[1], animal: 'vache' } }, bon, 'm²',
        'L’aire d’un rectangle, c’est longueur × largeur : ' + c[0] + ' × ' + c[1] + ' = ' + nb(bon) + ' m².', 'L’aire mesure toute la surface : imagine des carrés de 1 mètre rangés dans le pré.', [[2 * (c[0] + c[1]), 'Ça, c’est le tour du pré. On cherche la surface à l’intérieur.'], [c[0] + c[1], 'Pour compter des carrés rangés en lignes, on multiplie.']]);
    },
    poteaux: function () {
      var e = un([2, 3, 4]), a = entre(4, 9), b = entre(2, a - 1), L = a * e, l = b * e, bon = 2 * (a + b);
      return calcul({ k: 'poteaux', L: L, l: l, e: e }, 'On plante un poteau tous les ' + e + ' mètres, tout autour. Combien de poteaux ?', { champ: { L: L, l: l, animal: 'cheval' } }, bon, 'poteaux',
        'Le tour mesure ' + 2 * (L + l) + ' m. Sur un tour fermé, il y a autant de poteaux que d’espaces : ' + 2 * (L + l) + ' ÷ ' + e + ' = ' + bon + '.', 'Calcule le tour de l’enclos, puis cherche combien d’espaces de ' + e + ' mètres il contient.',
        [[bon + 1, 'Le tour se referme : le dernier espace revient au premier poteau.'], [bon + 4, 'Les poteaux des coins sont comptés deux fois.'], [2 * (L + l), 'C’est la longueur du tour, en mètres. On cherche les poteaux.']]);
    },
    largeur: function () {
      var c = cotes(), A = c[0] * c[1];
      return calcul({ k: 'largeur', A: A, L: c[0] }, 'L’aire de ce pré est de ' + nb(A) + ' m². Quelle est sa largeur ?', { champ: { L: c[0], l: null, dl: c[1], animal: 'chevre' } }, c[1], 'm',
        'Longueur × largeur = aire. ' + c[0] + ' × ' + c[1] + ' = ' + nb(A) + ', donc la largeur est de ' + c[1] + ' m.', 'Par combien faut-il multiplier ' + c[0] + ' pour trouver ' + nb(A) + ' ?', [[A - c[0], 'L’aire est une multiplication. Pour revenir en arrière, il faut partager.']]);
    }
  };

  /* ───────── 4. La vie du champ ───────── */
  var VIE = [
    q('De quoi une plante verte a-t-elle besoin pour fabriquer sa nourriture ?', 'pousse', 'de lumière, d’eau et du gaz carbonique de l’air', ['de terre à manger', 'de viande et d’eau', 'seulement d’engrais'], 'Avec la lumière, l’eau et le gaz carbonique, les feuilles fabriquent des sucres : c’est la photosynthèse.', 'Une plante n’avale rien. Pense à ce que captent ses feuilles et ses racines.'),
    q('Pourquoi un agriculteur ne sème-t-il pas du blé chaque année dans le même champ ?', 'ble', 'La terre s’épuise et les maladies du blé s’installent.', ['Le blé est interdit deux ans de suite.', 'La terre change de couleur.'], 'Changer de culture chaque année repose la terre et gêne les maladies : c’est la rotation des cultures.', 'Pense à ce que le blé prend dans le sol, et aux petits êtres qui vivent à ses dépens.'),
    q('Les pois et le trèfle enrichissent la terre. Comment ?', 'petitspois', 'Avec des bactéries de leurs racines, ils captent l’azote de l’air.', ['Leurs feuilles attirent la pluie.', 'Ils font fuir les vers de terre.'], 'Les bactéries logées dans leurs racines captent l’azote de l’air, un engrais naturel pour la culture suivante.', 'Cela se passe sous la terre, avec l’aide de minuscules êtres vivants.'),
    q('À quoi servent les vers de terre dans un champ ?', 'labour', 'Ils aèrent le sol et recyclent les débris de plantes.', ['Ils mangent les graines semées.', 'Ils arrosent les racines.'], 'Leurs galeries laissent passer l’air et l’eau, et ils transforment les débris en terre fertile.', 'Ils creusent des galeries et avalent des feuilles mortes.'),
    q('Pourquoi garder des haies autour des champs ?', 'herisson', 'Elles freinent le vent et abritent des animaux utiles.', ['Elles font mûrir le blé plus vite.', 'Elles empêchent la pluie de tomber.'], 'Une haie coupe le vent, retient la terre et abrite hérissons, oiseaux et insectes utiles.', 'Pense à ce qui se cache dans une haie, et à ce qui souffle sur la plaine.'),
    q('Les pucerons mangent les fèves. Quel animal peut aider sans produit chimique ?', 'fleur', 'la coccinelle', ['la limace', 'la sauterelle', 'la chenille'], 'La coccinelle et sa larve dévorent des dizaines de pucerons par jour : c’est la lutte biologique.', 'Trois de ces animaux mangent des plantes. Un seul mange d’autres insectes.'),
    q('Une fleur de pommier n’a reçu aucun pollen. Que se passe-t-il ?', 'arbre_printemps', 'Elle fane sans donner de pomme.', ['Elle donne une pomme plus grosse.', 'Elle se change en feuille.'], 'Sans pollen, pas de graine ni de fruit : le travail des abeilles est indispensable au verger.', 'Pour que le fruit se forme, un grain venu d’une autre fleur doit arriver.'),
    q('La vache a quatre poches à l’estomac. À quoi cela lui sert-il ?', 'vache', 'à digérer l’herbe, très dure à transformer', ['à garder de l’eau pour l’été', 'à fabriquer quatre sortes de lait'], 'Des microbes y décomposent l’herbe, que la vache remâche ensuite : elle est un ruminant.', 'L’herbe est pleine de fibres. Nous, nous ne pourrions pas nous en nourrir.'),
    q('Que veut dire « agriculture biologique » ?', 'salade', 'cultiver sans engrais ni pesticides chimiques de synthèse', ['cultiver sans eau', 'cultiver dans un laboratoire'], 'En bio, on nourrit la terre avec du fumier ou du compost, et on évite les produits chimiques de synthèse.', 'Cela parle de ce que l’on met, ou pas, sur les plantes et dans la terre.'),
    q('Pourquoi les tomates cueillies en hiver ont-elles souvent moins de goût ?', 'tomate', 'Il leur manque de la chaleur et du soleil.', ['Elles sont trop arrosées par la neige.', 'Ce sont des tomates très vieilles.'], 'La tomate est un fruit d’été : hors saison, elle manque de soleil, et la serre chauffée dépense beaucoup d’énergie.', 'Qu’a la tomate en été, et qui est rare en hiver ?')
  ];

  /* ───────── 5. Les rations ───────── */
  var RATIONS = {
    troupeau: function () {
      var a = entre(3, 6), r = entre(9, 15), b; do { b = entre(7, 14); } while (b === a); var bon = r * b;
      return calcul({ k: 'troupeau', a: a, t: a * r, b: b }, 'Combien de kilos de foin faut-il chaque jour pour ' + b + ' vaches ?', { fiche: [f('vache', a + ' vaches mangent', a * r + ' kg'), f('vache', b + ' vaches mangent', '?')] }, bon, 'kg',
        a * r + ' ÷ ' + a + ' = ' + r + ' kg par vache. ' + b + ' × ' + r + ' = ' + bon + ' kg.', 'Cherche d’abord ce que mange une seule vache.', [[a * r + b - a, 'Une vache de plus mange bien plus qu’un kilo ! Cherche la part d’une vache.'], [r, 'C’est la part d’une seule vache.']]);
    },
    stock: function () {
      var n = entre(4, 12), r = un([2, 3, 4]), bon = entre(12, 45), s = n * r * bon;
      return calcul({ k: 'stock', n: n, r: r, s: s }, 'Pendant combien de jours le stock de foin suffira-t-il ?', { fiche: [f('foin', 'en stock', nb(s) + ' kg'), f('mouton', 'moutons', n), f('foin', 'par mouton et par jour', r + ' kg')] }, bon, 'jours',
        'Le troupeau mange ' + n + ' × ' + r + ' = ' + n * r + ' kg par jour. ' + nb(s) + ' ÷ ' + n * r + ' = ' + bon + ' jours.', 'Combien de kilos tout le troupeau mange-t-il en un jour ?', [[s / n, 'Tu as partagé entre les moutons. Il reste à compter les jours.'], [s / r, 'Tu as compté comme s’il n’y avait qu’un mouton.']]);
    },
    melange: function () {
      var a = entre(3, 5), b = entre(1, 2), k = entre(6, 18), T = (a + b) * k, bon = a * k;
      return calcul({ k: 'melange', a: a, b: b, T: T }, 'On prépare ' + T + ' kg de mélange pour les poules. Combien de kilos de blé ?', { fiche: [f('ble', 'blé', a + ' parts'), f('mais', 'maïs', b + (b > 1 ? ' parts' : ' part'))] }, bon, 'kg',
        'Il y a ' + (a + b) + ' parts en tout : ' + T + ' ÷ ' + (a + b) + ' = ' + k + ' kg par part. Le blé : ' + a + ' × ' + k + ' = ' + bon + ' kg.', 'Compte toutes les parts ensemble, puis cherche combien pèse une part.', [[k, 'C’est le poids d’une seule part.'], [b * k, 'Ça, c’est le maïs.']]);
    },
    eau: function () {
      var v = entre(6, 15), l = un([60, 70, 80]), m = entre(10, 30), bon = v * l + m * 5;
      return calcul({ k: 'eau', v: v, l: l, m: m, w: 5 }, 'Combien de litres d’eau faut-il en une journée d’été ?', { fiche: [f('vache', v + ' vaches, chacune', l + ' L'), f('mouton', m + ' moutons, chacun', '5 L')] }, bon, 'L',
        v + ' × ' + l + ' = ' + nb(v * l) + ' et ' + m + ' × 5 = ' + m * 5 + '. En tout : ' + nb(bon) + ' litres.', 'Calcule l’eau des vaches, puis celle des moutons, et réunis les deux.', [[v * l, 'Tu as oublié les moutons.'], [m * 5, 'Tu as oublié les vaches.']]);
    }
  };

  /* ───────── 6. Le marché ───────── */
  var ETAL = [['fromage', 'fromage de chèvre', 3, 6], ['miel', 'pot de miel', 7, 9], ['oeuf', 'boîte d’œufs', 2, 4], ['melon', 'melon', 2, 4], ['pain', 'pain de campagne', 3, 5], ['beurre', 'motte de beurre', 3, 5]];
  var MARCHE = {
    monnaie: function () {
      var a, b, na, nz, t; do { a = MI.tire(ETAL, 2); b = a[1]; a = a[0]; na = entre(2, 5); nz = entre(2, 4); a = [a[0], a[1], entre(a[2], a[3])]; b = [b[0], b[1], entre(b[2], b[3])]; t = na * a[2] + nz * b[2]; } while (t >= 49 || t < 12);
      return calcul({ k: 'monnaie', a: na, pa: a[2], b: nz, pb: b[2] }, 'Un client paie avec un billet de 50 €. Combien lui rend-on ?', { fiche: [f(a[0], na + ' × ' + a[1], a[2] + ' € pièce'), f(b[0], nz + ' × ' + b[1], b[2] + ' € pièce')] }, 50 - t, '€',
        na + ' × ' + a[2] + ' + ' + nz + ' × ' + b[2] + ' = ' + t + ' €. On rend 50 − ' + t + ' = ' + (50 - t) + ' €.', 'Calcule d’abord le prix de tous les achats. Ensuite, regarde ce qui manque pour aller à 50.', [[t, 'C’est le prix à payer. On demande la monnaie rendue.'], [50 - a[2] - b[2], 'Regarde bien combien le client en achète de chaque.']]);
    },
    kilo: function () {
      var p = entre(2, 6), a = un([2, 3, 4, 5]), b; do { b = entre(6, 12); } while (b % a === 0); var x = un([['cerise', 'cerises'], ['fraise', 'fraises'], ['raisin', 'raisin'], ['tomate', 'tomates']]);
      return calcul({ k: 'kilo', a: a, t: a * p, b: b }, 'Combien coûtent ' + b + ' kg, au même prix ?', { fiche: [f(x[0], a + ' kg de ' + x[1], a * p + ' €'), f(x[0], b + ' kg de ' + x[1], '?')] }, b * p, '€',
        a * p + ' ÷ ' + a + ' = ' + p + ' € le kilo. ' + b + ' × ' + p + ' = ' + b * p + ' €.', 'Trouve d’abord le prix d’un seul kilo.', [[a * p + b - a, 'Un kilo de plus ne coûte pas un euro de plus. Cherche le prix d’un kilo.'], [p, 'C’est le prix d’un seul kilo.']]);
    },
    benefice: function () {
      var n = entre(20, 60), p = entre(3, 6), c = entre(25, 55), e = entre(12, 24), bon = n * p - c - e;
      if (bon < 10) return MARCHE.benefice();
      return calcul({ k: 'benefice', n: n, p: p, c: c, e: e }, 'Quel est le bénéfice, quand on a payé tous les frais ?', { fiche: [f('fromage', n + ' fromages, chacun', p + ' €'), f('sel', 'sel, moules et emballages', c + ' €'), f('outils', 'place au marché', e + ' €')] }, bon, '€',
        'On gagne ' + n + ' × ' + p + ' = ' + n * p + ' €. Les frais coûtent ' + (c + e) + ' €. Bénéfice : ' + n * p + ' − ' + (c + e) + ' = ' + bon + ' €.', 'Le bénéfice, c’est l’argent des ventes moins toutes les dépenses.', [[n * p, 'C’est l’argent des ventes. Il faut encore payer les frais.'], [n * p + c + e, 'Les frais se paient : on les enlève.'], [n * p - c, 'Tu as oublié de payer la place au marché.']]);
    },
    remise: function () {
      var r = un([10, 20, 25, 50]), p = (r === 25 ? 4 : r === 50 ? 2 : 10) * entre(r === 25 ? 5 : r === 50 ? 11 : 3, r === 25 ? 20 : r === 50 ? 40 : 9), b = p * r / 100;
      return calcul({ k: 'remise', p: p, r: r }, 'En fin de marché, on baisse le prix du panier de ' + r + ' %. Quel est le nouveau prix ?', { fiche: [f('pomme', 'le panier', p + ' €'), f('tomate', 'la baisse', '− ' + r + ' %')] }, p - b, '€',
        r + ' % de ' + p + ' €, c’est ' + b + ' €. Le nouveau prix : ' + p + ' − ' + b + ' = ' + (p - b) + ' €.', { 10: '10 %, c’est un dixième du prix. Enlève-le.', 20: '20 %, c’est deux dixièmes du prix. Enlève-les.', 25: '25 %, c’est un quart du prix. Enlève-le.', 50: '50 %, c’est la moitié du prix.' }[r], [[b, 'C’est la baisse. On demande le prix qui reste à payer.'], [p - r, 'Pour cent, ce n’est pas en euros : c’est une part du prix.'], [p + b, 'Le prix baisse.']]);
    }
  };

  /* ───────── 7. Le carnet de la fermière : moyennes et totaux ───────── */
  var CARNET = {
    moyenne: function () {
      var t, i, s; do { t = MI.nouvelleTable(); i = au(4); s = MI.somme(t.v[i]); } while (s % 4); var p = t.produits[i].nom;
      return calcul({ k: 'moyenne' }, 'En moyenne, combien de cagettes de ' + p + ' a-t-on récoltées par jour ?', { tableau: t, l: i, c: -1 }, s / 4, s > 4 ? 'cagettes' : 'cagette',
        t.v[i].join(' + ') + ' = ' + s + '. On partage en 4 jours : ' + s + ' ÷ 4 = ' + s / 4 + '.', 'La moyenne, c’est ce qu’on aurait chaque jour si tous les jours étaient pareils : additionne, puis partage.', [[s, 'C’est le total des quatre jours. Partage-le entre les jours.']]);
    },
    colonne: function () {
      var t = MI.nouvelleTable(), j = au(4), l = t.v.map(function (x) { return x[j]; }), s = MI.somme(l);
      return calcul({ k: 'colonne', kg: 8 }, 'Une cagette pèse 8 kg. Quelle masse a-t-on récoltée ' + t.jours[j] + ' ?', { tableau: t, l: -1, c: j }, 8 * s, 'kg',
        l.join(' + ') + ' = ' + s + ' cagettes ' + t.jours[j] + '. ' + s + ' × 8 = ' + 8 * s + ' kg.', 'Compte toutes les cagettes de la colonne « ' + t.jours[j] + ' », puis pense à leur masse.', [[s, 'C’est le nombre de cagettes. Chacune pèse 8 kg.']]);
    },
    ecart: function () {
      var t, a, b, A, B; do { t = MI.nouvelleTable(); a = au(4); b = au(4); A = MI.somme(t.v[a]); B = MI.somme(t.v[b]); } while (A < B + 3);
      return calcul({ k: 'ecart', a: a, b: b }, 'Sur les quatre jours, combien de cagettes de ' + t.produits[a].nom + ' a-t-on de plus que de ' + t.produits[b].nom + ' ?', { tableau: t, l: -1, c: -1, lignes: [a, b] }, A - B, 'de plus',
        maj(t.produits[a].nom) + ' : ' + A + '. ' + maj(t.produits[b].nom) + ' : ' + B + '. ' + A + ' − ' + B + ' = ' + (A - B) + '.', 'Calcule le total de chaque ligne, puis compare les deux totaux.', [[A, 'C’est le total des ' + t.produits[a].nom + '. Compare-le à l’autre.'], [A + B, 'Pour comparer, on soustrait.']]);
    },
    barres: function () {
      var t, i, s; do { t = MI.nouvelleTable(); i = au(4); s = MI.somme(t.v[i]); } while (s % 4); var p = t.produits[i];
      return calcul({ k: 'barres' }, 'Lis le diagramme : quelle est la moyenne par jour ?', { barres: { titre: 'Cagettes de ' + p.nom, id: p.id, noms: t.jours, v: t.v[i], c: -1 } }, s / 4, 'cagettes',
        t.v[i].join(' + ') + ' = ' + s + ', et ' + s + ' ÷ 4 = ' + s / 4 + ' cagettes par jour.', 'Lis la hauteur des quatre barres, additionne-les, puis partage en quatre jours.', [[s, 'C’est le total des quatre jours. Partage-le entre les jours.']]);
    },
    objectif: function () {
      var t, i, m, s, bon; do { t = MI.nouvelleTable(); i = au(4); s = MI.somme(t.v[i]); m = entre(5, 11); bon = 5 * m - s; } while (bon < 2 || bon > 20); var p = t.produits[i].nom;
      return calcul({ k: 'objectif', m: m }, 'On veut une moyenne de ' + m + ' cagettes de ' + p + ' sur cinq jours. Combien faut-il en récolter vendredi ?', { tableau: t, l: i, c: -1 }, bon, 'cagettes',
        'Il faut 5 × ' + m + ' = ' + 5 * m + ' cagettes en tout. On en a déjà ' + s + ' : il en manque ' + 5 * m + ' − ' + s + ' = ' + bon + '.', 'Une moyenne de ' + m + ' sur cinq jours, combien cela fait-il en tout ? Compare à ce qu’on a déjà.', [[5 * m, 'C’est le total voulu pour les cinq jours. Une partie est déjà récoltée.'], [m, 'Les autres jours n’ont pas tous donné ce nombre. Regarde le total.']]);
    }
  };

  /* ───────── 8. La rotation des cultures ───────── */
  var CULTURES = ['petitspois', 'ble', 'betterave', 'mais'], C_NOM = { petitspois: 'les petits pois', ble: 'le blé', betterave: 'la betterave', mais: 'le maïs' };
  function rotation(sens, faire) {
    return function () {
      var o = MI.melange(CULTURES), i = au(4), n = entre(sens > 0 ? 5 : 2, sens > 0 ? 14 : 9), j = (((i + sens * n) % 4) + 4) % 4, r = n % 4;
      var quand = sens > 0 ? 'dans ' + n + ' ans' : 'il y a ' + n + ' ans';
      return { type: 'choix', d: { k: 'rotation', ordre: o, i: i, n: sens * n }, texte: 'Cette année, le champ porte ' + C_NOM[o[i]] + '. Que ' + faire + ' ' + quand + ' ?', sujet: { ronde: o, ici: i }, bon: o[j], faux: o.filter(function (x) { return x !== o[j]; }), n: 4,
        aide: 'La ronde recommence tous les 4 ans. Enlève 4 autant de fois que tu peux à ' + n + ', puis ' + (sens > 0 ? 'avance' : 'recule') + ' du nombre d’années qui reste.',
        fait: maj(quand) + ' : ' + (r ? n + ' = ' + (n - r) + ' + ' + r + '. On ' + (sens > 0 ? 'avance' : 'recule') + ' de ' + r + ' sur la ronde : ' + C_NOM[o[j]] + '.' : 'la ronde a fait des tours complets, on retrouve ' + C_NOM[o[j]] + '.') };
    };
  }
  var ROTATION = {
    futur: rotation(1, 'portera-t-il'), passe: rotation(-1, 'portait-il'),
    retour: function () {
      var o = MI.melange(CULTURES), i = au(4), e = entre(1, 3), j = (i + e) % 4, tours = entre(1, 3), a = new Date().getFullYear(), bon = a + e + 4 * tours;
      return calcul({ k: 'retour', ordre: o, i: i, j: j, fois: tours + 1, a: a }, 'Nous sommes en ' + a + '. En quelle année verra-t-on ' + C_NOM[o[j]] + ' pour la ' + ['deuxième', 'troisième', 'quatrième'][tours - 1] + ' fois à partir de maintenant ?', { ronde: o, ici: i }, bon, '',
        'La première fois en ' + (a + e) + ', puis tous les 4 ans : ' + (tours > 1 ? 'on ajoute ' + tours + ' × 4' : 'on ajoute 4') + '. Ce sera en ' + bon + '.', 'Trouve d’abord l’année de la première fois. Ensuite, la même culture revient tous les 4 ans.', [[a + e, 'C’est la première fois. La ronde doit encore tourner.'], [bon + 4, 'Tu as compté un tour de trop : la première fois compte déjà.']]);
    }
  };

  /* ───────── 9. Le grand défi : du champ à la table ───────── */
  var DEFI = {
    camions: function () {
      var h = 4 * entre(4, 15), bon = h * 7 / 28;
      return calcul({ k: 'camions', h: h, t: 7, c: 28 }, 'Combien de camions remplira la moisson ?', { fiche: [f('ble', 'le champ', h + ' hectares'), f('moisson', 'par hectare', '7 tonnes'), f('grains', 'dans un camion', '28 tonnes')] }, bon, 'camions',
        h + ' × 7 = ' + h * 7 + ' tonnes de blé. ' + h * 7 + ' ÷ 28 = ' + bon + ' camions.', 'Combien de tonnes de blé donne tout le champ ? Range-les ensuite par 28.', [[h * 7, 'C’est la masse de blé, en tonnes. On demande les camions.']]);
    },
    farine: function () {
      var c = entre(3, 16), b = c * 100, bon = c * 75;
      return calcul({ k: 'farine', b: b, r: 75 }, 'Combien de kilos de farine blanche obtient-on ?', { fiche: [f('ble', 'blé à moudre', nb(b) + ' kg'), f('farine', 'on en tire en farine', '75 %')] }, bon, 'kg',
        '75 %, c’est 75 kg pour 100 kg de blé. ' + c + ' × 75 = ' + nb(bon) + ' kg de farine. Le reste, c’est surtout le son.', '75 % veut dire : pour 100 kg de blé, 75 kg de farine. Combien de fois 100 kg y a-t-il ?', [[b - 75, 'Pour cent, c’est une part : ce n’est pas 75 kilos à enlever.'], [c * 25, 'Ça, c’est ce qui reste après le moulin : le son.']]);
    },
    pains: function () {
      var s = entre(3, 12), k = 25, u = entre(20, 60), bon = s * k * 3 - u;
      return calcul({ k: 'pains', s: s, m: k, p: 3, u: u }, 'Le boulanger utilise toute la farine et vend ' + u + ' pains. Combien en reste-t-il ?', { fiche: [f('farine', s + ' sacs, chacun', k + ' kg'), f('pain', 'avec 1 kg de farine', '3 pains')] }, bon, 'pains',
        s + ' × 25 = ' + s * k + ' kg de farine, donc ' + s * k + ' × 3 = ' + s * k * 3 + ' pains. ' + s * k * 3 + ' − ' + u + ' = ' + bon + '.', 'Avance pas à pas : les kilos de farine, puis les pains cuits, puis ceux qui restent.', [[s * k * 3, 'C’est le nombre de pains cuits. Certains sont vendus.'], [s * k, 'C’est la masse de farine, en kilos.']]);
    },
    comte: function () {
      var v = 2 * entre(4, 12), j = entre(2, 6), bon = v * 25 * j / 10;
      return calcul({ k: 'comte', v: v, l: 25, j: j, f: 10 }, 'Combien de kilos de comté peut-on faire avec le lait de ' + j + ' jours ?', { fiche: [f('vache', 'vaches', v), f('traite', 'lait par vache et par jour', '25 L'), f('fromage', 'pour 1 kg de comté', '10 L')] }, bon, 'kg',
        v + ' × 25 × ' + j + ' = ' + nb(v * 25 * j) + ' litres de lait. ' + nb(v * 25 * j) + ' ÷ 10 = ' + bon + ' kg.', 'Calcule tout le lait trait pendant ces jours. Il faut 10 litres pour un seul kilo.', [[v * 25 * j, 'C’est le lait, en litres. Il en faut 10 pour un kilo.'], [v * 25 / 10, 'Tu as compté un seul jour.'], [v * 250 * j, 'Il faut beaucoup de lait pour peu de fromage : on partage.']]);
    },
    beurre: function () {
      var kg = entre(4, 18), L = kg * 20, bon = kg * 4;
      return calcul({ k: 'beurre', L: L, r: 20, g: 250 }, 'Combien de plaquettes de beurre peut-on mouler ?', { fiche: [f('traite', 'lait du jour', L + ' L'), f('beurre', 'pour 1 kg de beurre', '20 L'), f('beurre', 'une plaquette', '250 g')] }, bon, 'plaquettes',
        L + ' ÷ 20 = ' + kg + ' kg de beurre. Dans 1 kg, il y a 4 plaquettes de 250 g : ' + kg + ' × 4 = ' + bon + '.', 'Trouve d’abord les kilos de beurre. Combien de fois 250 g dans 1 kg, qui fait 1 000 g ?', [[kg, 'C’est la masse de beurre, en kilos. On demande les plaquettes.']]);
    }
  };

  // moins de cinq sortes de calculs : chacune passe deux fois, avec d'autres nombres
  function gens(o) { return function () { var l = Object.keys(o); if (l.length < 5) l = l.concat(l); return l.map(function (k) { return { gen: o[k], sorte: 'calcul' }; }); }; }
  MI[9] = [
    { id: 'parties', titre: 'Racine, feuille ou fruit ?', icone: 'betterave', saison: 'printemps', but: 8, bacs: BACS, bilan: 'Tu sais quelle partie de chaque plante on mange.', manches: function () { return PARTIES; } },
    { id: 'verger', titre: 'Le grand verger', icone: 'poire', saison: 'automne', but: 5, bilan: 'Tu sais compter les arbres, les caisses et les boîtes.', manches: gens(VERGER) },
    { id: 'enclos', titre: 'L’enclos', icone: 'mouton', saison: 'printemps', but: 5, bilan: 'Le tour pour la clôture, l’aire pour l’herbe : tu ne les confonds plus.', manches: gens(ENCLOS) },
    { id: 'vie', titre: 'Les secrets du champ', icone: 'labour', saison: 'ete', but: 7, bilan: 'Lumière, vers de terre, haies, abeilles : tu sais ce qui fait vivre un champ.', manches: function () { return VIE; } },
    { id: 'rations', titre: 'Les rations d’hiver', icone: 'foin', saison: 'hiver', but: 5, bilan: 'Aucun animal n’aura faim : tu sais partager le foin, l’eau et le grain.', manches: gens(RATIONS) },
    { id: 'marche', titre: 'La caisse du marché', icone: 'miel', saison: 'ete', but: 5, bilan: 'Monnaie, prix au kilo, bénéfice : tu tiens la caisse comme un pro.', manches: gens(MARCHE) },
    { id: 'carnet', titre: 'Le carnet de récolte', icone: 'fraise', saison: 'ete', but: 5, bilan: 'Tu sais calculer une moyenne et la faire parler.', manches: gens(CARNET) },
    { id: 'rotation', titre: 'La ronde des cultures', icone: 'petitspois', saison: 'automne', but: 5, bilan: 'Tu sais prévoir les cultures de demain, et retrouver celles d’hier.', manches: gens(ROTATION) },
    { id: 'grand', titre: 'Du champ à la table', icone: 'moulin', saison: 'hiver', but: 5, bilan: 'Bravo : tu pourrais diriger une vraie ferme !', manches: gens(DEFI) }
  ];
  var avant = MI.piste;
  MI.piste = function (id, t, v) { return id === 'parties' ? P_PARTIES[v] : avant(id, t, v); };
  if (noeud) module.exports = MI;
})(typeof window !== 'undefined' ? window : this);
