// La poste des petits facteurs : la série difficile (9). Neuf activités, dont quatre faites de calculs tirés au hasard.
// Un calcul : { d: ses nombres (d.k = la sorte), dit, lignes: [[dessin, nom, valeur]], tarifs, bon, unite, fait, aide, pieges: { réponse: conseil } }.
// verifier.js refait chaque calcul par un autre chemin. Tarifs et délais sont inventés ; codes postaux et décalages horaires (en hiver) sont vrais.
(function (racine) {
  'use strict';
  var P = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Poste;
  var NB = '\u00a0';
  function nb(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, NB); }
  function heure(m) { m = (m % 1440 + 1440) % 1440; return Math.floor(m / 60) + NB + 'h' + (m % 60 ? NB + (m % 60 < 10 ? '0' : '') + m % 60 : ''); }
  function duree(m) { var h = Math.floor(m / 60), r = m % 60; return (h ? h + NB + 'h' : '') + (h && r ? NB : '') + (r ? r + NB + 'min' : ''); }

  // les villes de la série : code → [ville, département]
  var LOIN = { '97110': ['Pointe-à-Pitre', '971'], '97100': ['Basse-Terre', '971'], '97200': ['Fort-de-France', '972'], '97220': ['La Trinité', '972'], '97300': ['Cayenne', '973'], '97310': ['Kourou', '973'], '97400': ['Saint-Denis', '974'], '97430': ['Le Tampon', '974'],
    '20000': ['Ajaccio', '2A'], '20137': ['Porto-Vecchio', '2A'], '20169': ['Bonifacio', '2A'], '20200': ['Bastia', '2B'], '20250': ['Corte', '2B'], '20260': ['Calvi', '2B'] };
  var NOMS = { '971': 'Guadeloupe', '972': 'Martinique', '973': 'Guyane', '974': 'La Réunion', '2A': 'Corse-du-Sud', '2B': 'Haute-Corse' };
  // par rapport à l'heure de Paris, en hiver ; « vol » : durée arrondie à l'heure depuis Paris
  var MONDE = { 'Montréal': [-6, 8], 'Fort-de-France': [-5, 9], 'Cayenne': [-4, 9], 'Dakar': [-1, 6], 'La Réunion': [3, 11], 'Tokyo': [8, 14], 'Nouméa': [10, 0] };

  function outils(rnd) {
    function e(a, b) { return a + Math.floor(rnd() * (b - a + 1)); }
    function un(t) { return t[Math.floor(rnd() * t.length)]; }
    return { e: e, un: un };
  }
  function tarif(p) { return P.TARIFS[P.tarifPour(p)].prix; }
  function calc(d, dit, lignes, bon, unite, fait, aide, pieges, plus) {
    var t = { d: d, dit: dit, lignes: lignes, bon: bon, unite: unite, fait: fait, aide: aide, pieges: {} };
    Object.keys(pieges || {}).forEach(function (k) { if (+k > 0 && +k !== bon) t.pieges[k] = pieges[k]; });
    Object.keys(plus || {}).forEach(function (k) { t[k] = plus[k]; });
    return t;
  }
  var POIDS = [12, 18, 35, 45, 80, 130, 180, 220];
  var G = {
    /* les tarifs */
    lot: function (o) {
      var p = o.un(POIDS), n = o.e(4, 9), t = tarif(p), b = n * t;
      return calc({ k: 'lot', p: p, n: n }, 'Combien coûte tout ce courrier, en centimes\u00a0?', [['enveloppe', 'lettres', n], ['balance', 'chacune', p + NB + 'g']], b, 'centimes', 'Une lettre de ' + p + ' g coûte ' + t + ' centimes\u00a0: ' + n + ' × ' + t + ' = ' + nb(b) + '.',
        'Cherche d’abord dans le tableau le tarif d’une seule lettre.', (function () { var x = {}; x[t] = 'C’est le prix d’une seule lettre.'; if (n * p <= 500) x[tarif(n * p)] = 'Les lettres ne partent pas dans la même enveloppe\u00a0: chacune a son timbre.'; return x; })(), { tarifs: true });
    },
    mixte: function (o) {
      var p = o.un([12, 18, 35, 45, 80]), q = o.un([130, 180, 220, 300]), a = o.e(3, 6), b = o.e(2, 4), t = tarif(p), u = tarif(q), r = a * t + b * u, x = {};
      x[t + u] = 'Tu as compté une seule lettre de chaque sorte.';
      return calc({ k: 'mixte', p: p, q: q, a: a, b: b }, 'Combien faut-il payer en tout, en centimes\u00a0?', [['enveloppe', a + ' lettres de', p + NB + 'g'], ['envJaune', b + ' lettres de', q + NB + 'g']], r, 'centimes', a + ' × ' + t + ' + ' + b + ' × ' + u + ' = ' + nb(a * t) + ' + ' + nb(b * u) + ' = ' + nb(r) + '.',
        'Calcule le prix de chaque paquet de lettres, puis additionne.', x, { tarifs: true });
    },
    rendu: function (o) {
      var p = o.un(POIDS), t = tarif(p), n = o.e(3, 6), r = 1000 - n * t; if (r <= 0) { n = 4; r = 1000 - n * t; }
      var x = {}; x[n * t] = 'C’est le prix des lettres. Combien reste-t-il sur 1\u00a0000 centimes\u00a0?';
      return calc({ k: 'rendu', p: p, n: n }, 'Un client paie avec un billet de 10 €. Combien de centimes lui rend-on\u00a0?', [['enveloppe', 'lettres', n], ['balance', 'chacune', p + NB + 'g']], r, 'centimes', n + ' × ' + t + ' = ' + nb(n * t) + ', et 1\u00a0000 − ' + nb(n * t) + ' = ' + nb(r) + '.',
        '10 €, c’est 1\u00a0000 centimes. Calcule d’abord le prix des lettres.', x, { tarifs: true });
    },
    economie: function (o) {
      var c = o.un([[15, 4], [15, 6], [18, 5], [30, 3], [40, 5], [45, 4], [60, 4], [80, 3], [90, 5]]), p = c[0], n = c[1], s = n * tarif(p), g = tarif(n * p), x = {};
      x[s] = 'C’est le prix des lettres séparées.'; x[g] = 'C’est le prix de la grande enveloppe.';
      return calc({ k: 'economie', p: p, n: n }, 'On met toutes ces lettres dans une seule enveloppe. Combien de centimes économise-t-on\u00a0?', [['enveloppe', 'lettres', n], ['balance', 'chacune', p + NB + 'g']], s - g, 'centimes', 'Séparées\u00a0: ' + n + ' × ' + tarif(p) + ' = ' + s + '. Ensemble, ' + n * p + ' g\u00a0: ' + g + '. On économise ' + s + ' − ' + g + ' = ' + (s - g) + ' centimes.',
        'Compare deux prix\u00a0: toutes les lettres séparées, et une seule enveloppe avec la masse totale.', x, { tarifs: true });
    },
    budget: function (o) {
      var p = o.un([35, 45, 80, 130, 180, 220]), t = tarif(p), r = Math.floor(1000 / t);
      var x = {}; x[r + 1] = 'Il manquerait quelques centimes pour la dernière lettre.';
      return calc({ k: 'budget', p: p }, 'Avec 10 €, combien de ces lettres peut-on envoyer au maximum\u00a0?', [['piece', 'en poche', '10' + NB + '€'], ['balance', 'une lettre', p + NB + 'g']], r, 'lettres', r + ' × ' + t + ' = ' + nb(r * t) + '. Une lettre de plus dépasserait 1\u00a0000 centimes. On peut en envoyer ' + r + '.',
        'Lis le tarif d’une lettre, puis cherche combien de fois il tient dans 1\u00a0000 centimes.', x, { tarifs: true });
    },
    /* les colis */
    volume: function (o) {
      var L = o.e(3, 6) * 10, l = o.e(2, 5) * 5, h = o.e(2, 5) * 5, b = L * l * h, x = {};
      x[L * l] = 'C’est l’aire du fond. Il reste à multiplier par la hauteur.'; x[L + l + h] = 'Pour un volume, on multiplie les trois mesures.';
      return calc({ k: 'volume', L: L, l: l, h: h }, 'Quel est le volume de ce colis\u00a0?', [['colis', 'longueur', L + NB + 'cm'], ['colis', 'largeur', l + NB + 'cm'], ['colis', 'hauteur', h + NB + 'cm']], b, 'cm³', L + ' × ' + l + ' × ' + h + ' = ' + nb(L * l) + ' × ' + h + ' = ' + nb(b) + '.',
        'Volume = longueur × largeur × hauteur.', x);
    },
    cubes: function (o) {
      var L = o.e(4, 8), l = o.e(3, 5), h = o.e(2, 5), b = L * l * h, x = {};
      x[L * l] = 'C’est une seule couche de boîtes. Combien y a-t-il de couches\u00a0?';
      return calc({ k: 'cubes', L: L, l: l, h: h }, 'Combien de boîtes cubiques de 10 cm de côté tiennent dans ce carton\u00a0?', [['colis', 'longueur', L * 10 + NB + 'cm'], ['colis', 'largeur', l * 10 + NB + 'cm'], ['colis', 'hauteur', h * 10 + NB + 'cm']], b, 'boîtes', L + ' boîtes en longueur, ' + l + ' en largeur, ' + h + ' couches\u00a0: ' + L + ' × ' + l + ' × ' + h + ' = ' + b + '.',
        'Compte les boîtes d’une couche, puis le nombre de couches.', x);
    },
    limite: function (o) {
      var n = o.e(3, 6), p = o.e(5, 12) * 50, e = o.un([150, 200, 250, 350]), b = 5000 - n * p - e, x = {};
      x[5000 - n * p] = 'N’oublie pas la masse de l’emballage.'; x[n * p + e] = 'C’est la masse du colis. Combien manque-t-il pour arriver à 5 kg\u00a0?';
      return calc({ k: 'limite', n: n, p: p, e: e }, 'Le colis ne doit pas dépasser 5 kg. Combien de grammes peut-on encore ajouter\u00a0?', [['livre', 'livres', n], ['balance', 'chaque livre', p + NB + 'g'], ['colis', 'emballage', e + NB + 'g']], b, 'g', n + ' × ' + p + ' + ' + e + ' = ' + nb(n * p + e) + ', et 5\u00a0000 − ' + nb(n * p + e) + ' = ' + nb(b) + '.',
        '5 kg, c’est 5\u00a0000 g. Calcule d’abord la masse du colis déjà rempli.', x);
    },
    camion: function (o) {
      var s = o.un([15, 25, 35, 45]), c = o.e(8, 20), r = o.e(1, s - 1), T = (c - 1) * s + r, x = {};
      x[c - 1] = 'Il resterait du courrier sur le quai\u00a0: il faut un chariot de plus.';
      return calc({ k: 'camion', T: T, s: s }, 'Combien de chariots faut-il pour emporter tous les colis\u00a0?', [['colis', 'colis', nb(T)], ['chariot', 'par chariot', s]], c, 'chariots', (c - 1) + ' chariots pleins emportent ' + nb((c - 1) * s) + ' colis. Il en reste ' + r + '\u00a0: il faut ' + c + ' chariots.',
        'Partage les colis en groupes. S’il en reste quelques-uns, il leur faut aussi un chariot.', x);
    },
    /* le suivi */
    trajet: function (o) {
      var a = o.e(6, 13) * 60 + o.e(3, 11) * 5, m = o.e(13, 38) * 5; if ((a + m) % 60 === 0) m += 5;
      var b = a + m, naif = (Math.floor(b / 60) - Math.floor(a / 60)) * 100 + b % 60 - a % 60, x = {}; x[naif] = 'Attention\u00a0: une heure, c’est 60 minutes, pas 100.';
      return calc({ k: 'trajet', a: a, b: b }, 'Combien de minutes a duré le trajet\u00a0?', [['vCamion', 'départ', heure(a)], ['vTri', 'arrivée', heure(b)]], m, 'min', 'De ' + heure(a) + ' à ' + heure(b) + '\u00a0: ' + (m >= 60 && m % 60 ? duree(m) + ', soit ' : '') + m + ' minutes.',
        'Va d’abord jusqu’à l’heure ronde suivante, puis continue. Compte tout en minutes.', x);
    },
    nuit: function (o) {
      var a = o.e(20, 22) * 60 + o.e(1, 11) * 5, b = o.e(2, 5) * 60 + o.e(1, 11) * 5, m = 1440 - a + b, x = {}; x[1440 - a] = 'Tu t’es arrêté à minuit. Le camion roule encore après.'; x[a - b] = 'Le camion arrive le lendemain\u00a0: passe par minuit.';
      return calc({ k: 'nuit', a: a, b: b }, 'Le camion roule toute la nuit. Combien de minutes dure le voyage\u00a0?', [['vCamion', 'départ le soir', heure(a)], ['vRecu', 'arrivée le matin', heure(b)]], m, 'min', 'Jusqu’à minuit\u00a0: ' + (1440 - a) + ' min. Après minuit\u00a0: ' + b + ' min. En tout\u00a0: ' + m + ' minutes.',
        'Coupe le voyage en deux\u00a0: avant minuit, puis après minuit.', x);
    },
    route: function (o) {
      var v = o.un([60, 80, 90, 100, 120]), m = o.un([45, 75, 90, 105, 135, 150]); while (v * m % 60) m += 15;
      var d = v * m / 60, x = {}; x[d] = 'C’est la distance, en kilomètres. On cherche une durée.';
      return calc({ k: 'route', v: v, d: d }, 'Combien de minutes le camion va-t-il rouler\u00a0?', [['vCamion', 'en 1 heure', v + NB + 'km'], ['plan', 'distance', d + NB + 'km']], m, 'min', v + ' km en 60 minutes, donc ' + d + ' km en ' + d + ' × 60 ÷ ' + v + ' = ' + m + ' minutes.',
        'Cherche d’abord combien de kilomètres il fait en une demi-heure ou en un quart d’heure.', x);
    },
    echelle: function (o) {
      var k = o.un([200, 250, 500, 1000]), c = o.e(6, 18), b = k * c, x = {}; x[c * 100] = 'Lis l’échelle\u00a0: un centimètre du plan vaut ' + nb(k) + ' m.';
      return calc({ k: 'echelle', m: k, c: c }, 'Sur le plan, la tournée mesure ' + c + ' cm. Quelle est sa vraie longueur, en mètres\u00a0?', [['plan', '1 cm sur le plan', nb(k) + NB + 'm'], ['vVelo', 'la tournée', c + NB + 'cm']], b, 'm', c + ' × ' + nb(k) + ' = ' + nb(b) + ' m' + (b % 1000 ? '.' : ', soit ' + b / 1000 + ' km.'),
        'Chaque centimètre du plan vaut la même longueur en vrai.', x);
    },
    /* l'heure d'ailleurs */
    ailleurs: function (o) {
      var v = o.un(Object.keys(MONDE)), z = MONDE[v][0], h = z < 0 ? o.e(8, 21) : o.e(1, 23 - z), b = h + z, x = {}; x[h - z] = z < 0 ? 'À ' + v + ', il est plus tôt qu’à Paris.' : 'À ' + v + ', il est plus tard qu’à Paris.';
      return calc({ k: 'ailleurs', v: v, h: h }, 'Quelle heure est-il à ' + v + '\u00a0?', [['pendule', 'à Paris', h + NB + 'h'], ['vAvion', v, (z < 0 ? '−' : '+') + NB + Math.abs(z) + NB + 'h']], b, 'h', h + (z < 0 ? ' − ' : ' + ') + Math.abs(z) + ' = ' + b + '\u00a0: il est ' + b + ' h à ' + v + '.',
        'Le signe + veut dire «\u00a0plus tard qu’à Paris\u00a0», le signe − veut dire «\u00a0plus tôt\u00a0».', x);
    },
    retourParis: function (o) {
      var v = o.un(Object.keys(MONDE)), z = MONDE[v][0], p = z < 0 ? o.e(8, 22) : o.e(1, 23 - z), h = p + z, x = {}; x[h + z] = 'On part de l’heure de ' + v + '\u00a0: il faut faire le calcul à l’envers.';
      return calc({ k: 'retourParis', v: v, h: h }, 'Une amie poste une lettre à ' + v + '. Quelle heure est-il à Paris à ce moment-là\u00a0?', [['pendule', 'à ' + v, h + NB + 'h'], ['vAvion', 'décalage avec Paris', (z < 0 ? '−' : '+') + NB + Math.abs(z) + NB + 'h']], p, 'h', 'On fait l’inverse\u00a0: ' + h + (z < 0 ? ' + ' : ' − ') + Math.abs(z) + ' = ' + p + '. Il est ' + p + ' h à Paris.',
        'Paris + décalage = l’heure là-bas. Fais donc le calcul à l’envers.', x);
    },
    vol: function (o) {
      var v = o.un(['Montréal', 'Fort-de-France', 'Cayenne', 'Dakar', 'La Réunion']), z = MONDE[v][0], t = MONDE[v][1], h = z > 0 ? o.e(6, 9) : o.e(8, 15), b = h + t + z, x = {}; x[h + t] = 'C’est l’heure de Paris à l’arrivée. Il faut encore compter le décalage.'; x[h + z] = 'N’oublie pas la durée du vol.';
      return calc({ k: 'vol', v: v, h: h }, 'Le courrier s’envole pour ' + v + '. Quelle heure est-il là-bas quand l’avion se pose\u00a0?', [['pendule', 'départ de Paris', h + NB + 'h'], ['vAvion', 'durée du vol', t + NB + 'heures'], ['plan', 'décalage', (z < 0 ? '−' : '+') + NB + Math.abs(z) + NB + 'h']], b, 'h', h + ' + ' + t + ' = ' + (h + t) + ', l’heure de Paris. ' + (h + t) + (z < 0 ? ' − ' : ' + ') + Math.abs(z) + ' = ' + b + '\u00a0: il est ' + b + ' h à ' + v + '.',
        'Ajoute d’abord la durée du vol, puis applique le décalage.', x);
    },
    codes: function (o) {
      var c = o.un([['35', 3, 1000], ['974', 2, 100], ['13', 3, 1000], ['973', 2, 100]]);
      return calc({ k: 'codes', deb: c[0] }, 'Combien de codes à cinq chiffres commencent par ' + c[0] + '\u00a0?', [['enveloppe', 'le premier', c[0] + '00000'.slice(c[0].length)], ['enveloppe', 'le dernier', c[0] + '99999'.slice(c[0].length)]], c[2], 'codes', 'Il reste ' + c[1] + ' chiffres à choisir, 10 choix à chaque fois\u00a0: ' + (c[1] === 3 ? '10 × 10 × 10' : '10 × 10') + ' = ' + nb(c[2]) + '.',
        'Combien de chiffres reste-t-il à choisir\u00a0? Pour chacun, il y a dix possibilités.', (function () { var x = {}; x[c[2] - 1] = 'Compte aussi le premier code, celui qui finit par des zéros.'; x[c[1] * 10] = 'Les choix se multiplient, ils ne s’ajoutent pas.'; return x; })());
    }
  };

  /* le courrier secret : chaque lettre avancée de k rangs dans l'alphabet */
  function coder(m, k) { return m.split('').map(function (c) { return String.fromCharCode((c.charCodeAt(0) - 65 + k + 26) % 26 + 65); }).join(''); }
  var MOTS = [['COLIS', 'CARTE', 'BUREAU', 'VOILE'], ['TRAIN', 'TRESOR', 'TIMBRE', 'TARIF'], ['PIGEON', 'PLUMES', 'PALAIS', 'PAPIER'], ['LETTRE', 'LUTINS', 'LIVRES', 'LISTES'], ['MATIN', 'MIDI', 'MAISON', 'MESSAGE'], ['FACTEUR', 'FENETRE', 'FROMAGE', 'FANFARE']]
    .map(function (l) { var n = l[0].length; return l.filter(function (m) { return m.length === n; }); }).filter(function (l) { return l.length >= 3; });
  // dans une autre langue, le mot à coder est un mot de cette langue (la traduction garde le nombre de lettres)
  function mots(l) { var L = racine.Langues; return L && L.active ? l.map(function (m) { var t = L.t(m); return /^[A-Z]+$/.test(t) && t.length === m.length ? t : m; }) : l; }
  function cle(k) { return 'Clé\u00a0: A → ' + coder('A', k) + ', B → ' + coder('B', k) + ', C → ' + coder('C', k); }
  var S = {
    decoder: function (o) {
      var l = mots(o.un(MOTS)), i = o.e(0, l.length - 1), k = o.e(2, 5);
      return { d: { k: 'decoder', m: l[i], n: k }, t: 'choix', vue: 'texte', carton: { titre: 'Message secret', lignes: [coder(l[i], k), cle(k)] }, dit: 'Chaque lettre a avancé dans l’alphabet. Quel mot se cache ici\u00a0?', options: l.map(function (m) { return { txt: m }; }), bon: i,
        aide: 'Pour lire, recule\u00a0: ' + coder('A', k) + ' redevient A. Commence par les deux premières lettres.', apres: 'Oui\u00a0! On recule chaque lettre de ' + k + ' rangs\u00a0: ' + l[i] + '.' };
    },
    encoder: function (o) {
      var m = o.un(mots(o.un(MOTS))), k = o.e(2, 5), b = coder(m, k), f = [coder(m, k + 1), coder(m, -k), b.slice(0, -1) + coder(b.slice(-1), 1)], i = o.e(0, 3), l = f.slice(); l.splice(i, 0, b);
      return { d: { k: 'encoder', m: m, n: k }, t: 'choix', vue: 'texte', carton: { titre: 'À coder', lignes: [m, cle(k)] }, dit: 'À toi d’écrire en secret\u00a0! Comment s’écrit ce mot avec cette clé\u00a0?', options: l.map(function (x) { return { txt: x }; }), bon: i,
        aide: 'Avance chaque lettre de ' + k + ' rangs, et vérifie jusqu’à la dernière.', apres: 'Oui\u00a0! Chaque lettre avance de ' + k + ' rangs\u00a0: ' + b + '.' };
    }
  };
  function tirer(gen, rnd) { var o = outils(rnd || Math.random); return (G[gen] || S[gen])(o); }
  function calculs(l) { return l.map(function (g) { return { t: G[g] ? 'calcul' : 'choix', gen: g }; }); }

  function pli(cp, qui, rue) { return { pli: [qui, rue, cp + ' ' + LOIN[cp][0]], bac: LOIN[cp][1], dit: cp + ' ' + LOIN[cp][0] }; }
  function bac(n) { return { id: n, gros: n, nom: NOMS[n] }; }
  function choix(img, dit, options, bon, aide, apres) { return { t: 'choix', vue: 'titre', img: img, dit: dit, options: options.map(function (x) { return { txt: x }; }), bon: bon, aide: aide, apres: apres }; }

  P.ACTIVITES[9] = [
    { id: 'loin', nom: 'Le courrier des îles', img: 'vAvion', quoi: 'Les codes de l’outre-mer et de la Corse',
      retenir: 'Pour l’outre-mer, on lit les trois premiers chiffres du code postal\u00a0: 974, c’est La Réunion. En Corse, les codes commencent par 20.', vrai: 'Cherche La Réunion, la Guyane et la Corse sur un globe ou une carte.',
      manches: [
        { t: 'tri', dit: 'Ces lettres partent très loin. Regarde les trois premiers chiffres du code postal.', bacs: ['971', '972', '973', '974'].map(bac),
          objets: [pli('97110', 'Mme Rose Fabre', '5 rue du Soleil'), pli('97400', 'M. Sami Perrin', '18 rue des Palmiers'), pli('97300', 'Inès Bonnet', '2 place de la Fontaine'), pli('97200', 'M. Tom Arnaud', '6 allée des Orchidées'), pli('97430', 'Zoé Chevalier', '11 rue du Volcan'), pli('97310', 'Mme Lola Marty', '8 rue de la Fusée'), pli('97220', 'Paul Lafon', '3 rue de la Plage'), pli('97100', 'Nina Blin', '9 rue du Port')],
          aide: { '971': 'Lis les trois premiers chiffres\u00a0: 971.', '972': 'Lis les trois premiers chiffres\u00a0: 972.', '973': 'Lis les trois premiers chiffres\u00a0: 973.', '974': 'Lis les trois premiers chiffres\u00a0: 974.' } },
        { t: 'tri', dit: 'En Corse, 200 et 201 vont en Corse-du-Sud (2A), 202 va en Haute-Corse (2B). Trie\u00a0!', bacs: ['2A', '2B'].map(bac),
          objets: [pli('20200', 'M. Léon Martel', '7 rue du Port'), pli('20000', 'Mme Lina Giraud', '3 rue de la Plage'), pli('20137', 'Téo Leclercq', '25 rue des Pins'), pli('20250', 'Rose Dubourg', '16 rue de la Montagne'), pli('20169', 'Hugo Blin', '4 rue de la Falaise'), pli('20260', 'Mme Zoé Klein', '12 rue du Phare')],
          aide: { '2A': 'Le code commence par 200 ou 201\u00a0: c’est la Corse-du-Sud, 2A.', '2B': 'Le code commence par 202\u00a0: c’est la Haute-Corse, 2B.' } },
        choix('vAvion', 'Quel code postal est celui d’une ville de Guyane\u00a0?', ['97400', '97300', '73000'], 1, 'La Guyane porte le numéro 973. Lis les trois premiers chiffres.', 'Oui\u00a0! 97300, c’est Cayenne.'),
        choix('vBateau', 'Pourquoi une lettre pour La Réunion prend-elle l’avion, alors que La Réunion est en France\u00a0?', ['Parce que c’est une île, à plus de 9\u00a0000 km de Paris.', 'Parce qu’il n’y a pas de facteur là-bas.', 'Parce que l’avion coûte moins cher.'], 0, 'Imagine un globe\u00a0: La Réunion est dans l’océan Indien.', 'Oui\u00a0! C’est un département français, dans l’océan Indien.'),
        { t: 'calcul', gen: 'codes' }
      ] },
    { id: 'guichet', nom: 'Au guichet', img: 'piece', quoi: 'Tarifs, monnaie à rendre, économies', retenir: 'On lit le tarif d’une lettre, puis on multiplie. 1 euro, c’est 100 centimes.', vrai: 'Regarde le prix d’un vrai timbre. Combien coûteraient dix lettres\u00a0?',
      manches: calculs(['lot', 'rendu', 'mixte', 'economie', 'budget', 'mixte']) },
    { id: 'colis9', nom: 'L’atelier des colis', img: 'colis', quoi: 'Volumes, masses et chargement', retenir: 'Le volume d’un colis, c’est longueur × largeur × hauteur. Un kilogramme, c’est 1\u00a0000 grammes.', vrai: 'Mesure une boîte à chaussures et calcule son volume.',
      manches: calculs(['cubes', 'volume', 'limite', 'camion', 'volume', 'limite']) },
    { id: 'officielle', nom: 'La lettre officielle', img: 'maitresse', quoi: 'Écrire à une mairie, à un directeur, à un musée', retenir: 'Une lettre officielle a un lieu et une date, un objet, un «\u00a0vous\u00a0», et une formule de politesse complète.', vrai: 'Écris à la mairie ou à un musée pour poser une vraie question.',
      manches: [
        { t: 'place', vue: 'ordre', colonne: true, noms: ['Le lieu et la date', 'L’appel', 'La demande', 'La politesse', 'La signature'], dit: 'Lina écrit au musée. Remets sa lettre officielle dans l’ordre.',
          jetons: [{ txt: 'Nantes, le 3 mars', trou: 0 }, { txt: 'Madame la Directrice,', trou: 1 }, { txt: 'Notre classe aimerait visiter votre musée.', trou: 2 }, { txt: 'Je vous prie d’agréer mes salutations.', trou: 3 }, { txt: 'Lina Macé, élève de CM2', trou: 4 }], aide: 'Le lieu et la date viennent tout en haut, la signature tout en bas.' },
        choix('enveloppe', 'La lettre porte la ligne «\u00a0Objet\u00a0: demande de visite\u00a0». À quoi sert l’objet\u00a0?', ['À dire en quelques mots le sujet de la lettre.', 'À dire quel cadeau est dans l’enveloppe.', 'À écrire son adresse.'], 0, 'La directrice reçoit cent lettres par jour. Que veut-elle savoir tout de suite\u00a0?', 'Oui\u00a0! On sait aussitôt de quoi parle la lettre.'),
        { t: 'tri', dit: 'La même idée se dit de trois façons. Range chaque phrase dans son registre.', bacs: [{ id: 'soutenu', img: 'maitresse', nom: 'Soutenu' }, { id: 'courant', img: 'crayon', nom: 'Courant' }, { id: 'familier', img: 'copain', nom: 'Familier' }],
          objets: [{ mot: 'Auriez-vous l’obligeance de me répondre\u00a0?', bac: 'soutenu' }, { mot: 'Pouvez-vous me répondre, s’il vous plaît\u00a0?', bac: 'courant' }, { mot: 'Réponds-moi vite, hein\u00a0!', bac: 'familier' }, { mot: 'Je vous saurais gré de votre aide.', bac: 'soutenu' }, { mot: 'Je vous remercie de votre aide.', bac: 'courant' }, { mot: 'Merci, t’es trop fort\u00a0!', bac: 'familier' }],
          aide: { soutenu: 'Des mots rares, très polis\u00a0: c’est le registre soutenu.', courant: 'Une phrase polie, avec des mots de tous les jours\u00a0: c’est courant.', familier: 'On parle comme à un copain\u00a0: c’est familier.' } },
        choix('crayon', 'Quelle phrase convient pour demander une visite\u00a0?', ['On veut venir, c’est quand\u00a0?', 'Serait-il possible de visiter votre musée en mai\u00a0?', 'Tu nous laisses entrer en mai\u00a0?'], 1, 'Cherche une demande polie, avec «\u00a0votre\u00a0».', 'Oui\u00a0! Le conditionnel «\u00a0serait-il\u00a0» rend la demande polie.'),
        choix('crayon', 'Quel mot relie bien ces deux idées\u00a0? «\u00a0Nous étudions les volcans, … nous aimerions voir votre exposition.\u00a0»', ['mais', 'car', 'c’est pourquoi'], 2, 'La deuxième idée est la conséquence de la première.', 'Oui\u00a0! «\u00a0C’est pourquoi\u00a0» annonce une conséquence.'),
        choix('maitresse', 'Quelle formule termine une lettre officielle\u00a0?', ['Je vous prie d’agréer, Madame, mes salutations distinguées.', 'Bisous, Madame la Directrice\u00a0!', 'À plus tard, au musée\u00a0!'], 0, 'C’est la formule la plus longue et la plus polie.', 'Oui\u00a0! C’est la formule de politesse complète.')
      ] },
    { id: 'suivi', nom: 'Le suivi du courrier', img: 'vCamion', quoi: 'Durées, vitesse et échelle', retenir: 'Une heure, c’est 60 minutes. Pour une durée, on avance d’heure ronde en heure ronde.', vrai: 'Chronomètre ton trajet jusqu’à l’école, en minutes.',
      manches: calculs(['trajet', 'nuit', 'route', 'echelle', 'trajet', 'route']) },
    { id: 'fuseaux', nom: 'L’heure d’ailleurs', img: 'pendule', quoi: 'Décalage horaire et avions postaux', retenir: 'La Terre tourne\u00a0: quand il est midi à Paris, il fait encore nuit à Montréal et déjà soir à Tokyo.', vrai: 'Avant de téléphoner très loin, cherche l’heure qu’il est là-bas.',
      manches: [{ t: 'choix', vue: 'titre', img: 'pendule', dit: 'Pourquoi n’est-il pas la même heure à Paris et à Tokyo\u00a0?', options: [{ txt: 'La Terre tourne\u00a0: le Soleil n’éclaire pas tous les pays en même temps.' }, { txt: 'Les horloges de Tokyo vont plus vite.' }, { txt: 'Tokyo est plus près du Soleil.' }], bon: 0, aide: 'Pense à une lampe qui éclaire un ballon qui tourne.', apres: 'Oui\u00a0! Pendant que Paris se réveille, Tokyo voit déjà le soir arriver.' }].concat(calculs(['ailleurs', 'retourParis', 'vol', 'ailleurs', 'vol'])) },
    { id: 'accords', nom: 'La lettre sans faute', img: 'crayon', quoi: 'Accords, participes et homophones', retenir: 'Avec «\u00a0avoir\u00a0», le participe s’accorde avec le complément d’objet s’il est placé avant\u00a0: la lettre que j’ai écrite.', vrai: 'Relis ta prochaine lettre trois fois\u00a0: les verbes, les accords, les points.',
      manches: [
        ['La lettre que j’ai … est partie ce matin.', ['écrit', 'écrite', 'écrire'], 1, 'Qu’est-ce qui est écrit\u00a0? «\u00a0La lettre\u00a0», placée avant le verbe.', 'Oui\u00a0! «\u00a0Que\u00a0» remplace la lettre, placée avant\u00a0: écrite.'],
        ['Les cartes sont … hier.', ['arrivées', 'arrivé', 'arrivés'], 0, 'Avec «\u00a0être\u00a0», le participe s’accorde avec le sujet\u00a0: les cartes.', 'Oui\u00a0! Les cartes\u00a0: féminin pluriel.'],
        ['Pourriez-vous m’… un catalogue\u00a0?', ['envoyé', 'envoyez', 'envoyer'], 2, 'Remplace par «\u00a0vendre\u00a0» ou «\u00a0vendu\u00a0»\u00a0: lequel sonne juste\u00a0?', 'Oui\u00a0! Pourriez-vous me vendre\u00a0: c’est l’infinitif.'],
        ['Nous avons … votre colis.', ['reçus', 'reçu', 'reçut'], 1, 'Le colis est placé après le verbe\u00a0: le participe ne s’accorde pas.', 'Oui\u00a0! Le complément est après\u00a0: reçu, sans s.'],
        ['Léa range … timbres dans son album.', ['ces', 'c’est', 'ses'], 2, 'Ce sont les siens, à elle.', 'Oui\u00a0! Ses timbres\u00a0: les siens.'],
        ['Les timbres que tu m’as … sont magnifiques.', ['offerts', 'offert', 'offertes'], 0, 'Qu’est-ce qui est offert\u00a0? Les timbres, placés avant. Quel est leur genre\u00a0?', 'Oui\u00a0! Les timbres\u00a0: masculin pluriel, placés avant.'],
        ['Dites-moi … vous passerez à la poste.', ['quant', 'quand', 'qu’en'], 1, 'On parle d’un moment\u00a0: à quel moment\u00a0?', 'Oui\u00a0! «\u00a0Quand\u00a0» parle du temps.']
      ].map(function (x) { return choix('crayon', 'Quel mot faut-il écrire\u00a0? «\u00a0' + x[0] + '\u00a0»', x[1], x[2], x[3], x[4]); }) },
    { id: 'secret', nom: 'Le courrier secret', img: 'cadenas', quoi: 'Coder et décoder un message', retenir: 'Pour coder, on avance chaque lettre du même nombre de rangs. Pour lire, on recule d’autant.', vrai: 'Écris un message codé à un ami, et donne-lui la clé.',
      manches: calculs(['decoder', 'encoder', 'decoder', 'encoder', 'decoder']) },
    { id: 'tournee9', nom: 'La grande tournée', img: 'vVelo', quoi: 'Cinq maisons, un seul meilleur chemin', retenir: 'Avec cinq maisons, il existe 120 ordres possibles\u00a0: un bon plan vaut mieux que le hasard.', vrai: 'Avant les courses, prépare le trajet le plus court dans le magasin.',
      manches: [
        { t: 'tournee', dit: 'Cinq maisons\u00a0! Cherche l’ordre qui fait le moins de cases, avec le retour à la poste.', depart: [0, 0], maisons: [[2, 3], [6, 1], [4, 4], [0, 4], [4, 0]] },
        { t: 'tournee', dit: 'La poste est au milieu, cette fois. Évite de repasser au même endroit.', depart: [3, 2], maisons: [[0, 1], [6, 0], [1, 4], [5, 3], [3, 0]] },
        { t: 'tournee', dit: 'Dernière tournée de chef\u00a0! Compare deux chemins avant de valider.', depart: [6, 4], maisons: [[0, 0], [2, 2], [5, 1], [0, 3], [3, 4]] }
      ] }
  ];
  P.GRADES[9] = [[0, 'Facteur du monde'], [3, 'Receveur'], [6, 'Inspecteur'], [9, 'Grand maître postal']];
  P.tirer = tirer; P.GENRES = Object.keys(G).concat(Object.keys(S)); P.LOIN = LOIN; P.MONDE = MONDE;
  if (typeof module !== 'undefined' && module.exports) module.exports = P;
})(typeof window !== 'undefined' ? window : this);
