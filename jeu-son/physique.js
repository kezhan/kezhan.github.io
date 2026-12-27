/* La physique du labo : tous les nombres et tous les calculs, sans écran ni haut-parleur. Le son (son.js), l'onde dessinée (jeu.js) et le contrôle (verifier.js) partent tous d'ici :
 * ce que l'enfant voit, ce qu'il entend et ce qui est écrit sont donc la même chose. Les sources sont dans outils-jeux/sources.md.
 * Un son tenu est une liste de « partiels » : [fréquence en hertz, amplitude]. Le premier est le son de base. */
(function () {
  'use strict';
  var P = {}, DEMI = P.DEMI = Math.pow(2, 1 / 12);

  /* ---------- le volume : jamais fort, et de plus en plus doux vers l'aigu ---------- */
  P.TROP_AIGU = 4000;                                                      // au-dessus, le jeu ne joue rien : il montre seulement
  P.prudent = function (f) { return f > P.TROP_AIGU ? 0 : Math.min(1, 700 / f); };
  // ramène un son à une amplitude totale de 1 au plus, puis applique la prudence
  P.doser = function (l) { var s = l.reduce(function (t, x) { return t + Math.abs(x[1]); }, 0), k = s > 1 ? 1 / s : 1; return l.map(function (x) { return [x[0], x[1] * k * P.prudent(x[0])]; }).filter(function (x) { return x[1] > 0; }); };

  /* ---------- ce qui vibre ---------- */
  // une règle serrée au bord de la table : la fréquence suit 1/L². 80 Hz pour 10 cm qui dépassent (une règle d'acier d'environ un millimètre)
  P.regle = function (cm) { return 80 * Math.pow(10 / cm, 2); };
  P.sonRegle = function (cm) { var f = P.regle(cm); return [[f, 0.5], [2 * f, 0.26], [3 * f, 0.16], [4 * f, 0.08]]; };      // la règle claque contre la table : le son n'est pas pur
  // une corde (Mersenne) : deux fois plus courte, deux fois plus vite ; quatre fois plus tendue, deux fois plus vite ; deux fois plus grosse, deux fois moins vite
  P.corde = function (longueur, tension, grosseur) { return 220 * Math.sqrt(tension) / (longueur * grosseur); };
  P.tension = function (crans) { return Math.pow(DEMI, 2 * crans); };      // un cran de cheville : un demi-ton
  P.sonCorde = function (f) { return P.harmoniques(f, [1, 2, 3, 4, 5]); };
  // les harmoniques : 2, 3, 4… fois la fréquence de base, chacune d'autant plus douce qu'elle est haute
  P.harmoniques = function (f, rangs) { return rangs.map(function (n) { return [f * n, 1 / n]; }); };
  P.pur = function (f) { return [[f, 1]]; };
  P.valeur = function (partiels, t) { for (var s = 0, i = 0; i < partiels.length; i++) s += partiels[i][1] * Math.sin(2 * Math.PI * partiels[i][0] * t); return s; };
  P.battements = function (a, b) { return Math.abs(a - b); };

  /* ---------- des clics de plus en plus rapides ---------- */
  // une boucle qui tombe juste : un nombre entier de clics dans la durée ; rend les échantillons. voies : [[clics par seconde, hauteur du petit choc]]
  P.clics = function (voies, taux) {
    var c = P.pgcd(voies), d = Math.ceil(c) / c, n = Math.round(d * taux), s = new Float32Array(n);
    voies.forEach(function (v) {
      var combien = Math.round(v[0] * d), long = Math.min(taux * 0.012, taux / v[0] * 0.9), k, i, o;
      for (k = 0; k < combien; k++) for (o = Math.round(k * n / combien), i = 0; i < long; i++) s[(o + i) % n] += 0.5 / voies.length * Math.exp(-i / taux * 700) * Math.cos(2 * Math.PI * v[1] * i / taux);
    });
    return { s: s, duree: n / taux };
  };
  P.pgcd = function (voies) { return voies.length > 1 ? voies[0][0] / 3 : voies[0][0]; };      // trois coups contre deux : un tour vaut le tiers du premier
  P.SEUIL_NOTE = 30;                                                       // vers 20 à 30 par seconde, l'oreille n'entend plus des coups, mais une note

  /* ---------- le la, au fil du temps ---------- */
  P.LAS = [{ hz: 392, quand: 'France, 18e siècle', dit: 'Trois cent quatre-vingt-douze : en France, au dix-huitième siècle, le la descendait parfois jusque-là.' }, { hz: 415, quand: 'Musique baroque', dit: 'Quatre cent quinze : le la choisi aujourd’hui par beaucoup d’orchestres de musique baroque.' }, { hz: 435, quand: 'France, 1859', dit: 'Quatre cent trente-cinq : en 1859, la France choisit ce la. Il montait sans cesse, et les chanteurs se plaignaient !' }, { hz: 440, quand: 'Londres, 1939', dit: 'Quatre cent quarante : le la choisi à Londres, en 1939, pour beaucoup de pays.' }, { hz: 443, quand: 'Berlin', dit: 'Quatre cent quarante-trois : le grand orchestre de Berlin joue un peu plus haut.' }];

  /* ---------- qui entend quoi : à 60 décibels, sauf la chauve-souris (70), dans les audiogrammes de Heffner ---------- */
  P.OREILLES = [{ id: 'elephant', nom: 'L’éléphant', de: 17, a: 10500 }, { id: 'enfant', nom: 'Toi', de: 20, a: 20000 }, { id: 'chien', nom: 'Le chien', de: 67, a: 45000 }, { id: 'chauve', nom: 'La chauve-souris', de: 2600, a: 110000 }];
  P.entendent = function (f) { return P.OREILLES.filter(function (o) { return f >= o.de && f <= o.a; }).map(function (o) { return o.id; }); };
  P.ECHELLE = [10, 120000]; P.surEchelle = function (x) { return P.ECHELLE[0] * Math.pow(P.ECHELLE[1] / P.ECHELLE[0], x); }; P.place = function (f) { return Math.log(f / P.ECHELLE[0]) / Math.log(P.ECHELLE[1] / P.ECHELLE[0]); };

  /* ---------- les rapports et les gammes ---------- */
  P.cents = function (r) { return 1200 * Math.log(r) / Math.LN2; };
  P.DO = 440 * Math.pow(DEMI, -9);                                         // le do du milieu du piano, 261,6 Hz
  P.replier = function (r) { while (r >= 2 - 1e-9) r /= 2; while (r < 1 - 1e-9) r *= 2; return r; };
  P.quintes = function (n) { return P.replier(Math.pow(1.5, n)); };        // n quintes de suite, ramenées dans une octave
  P.COMMA = Math.pow(3, 12) / Math.pow(2, 19);                             // douze quintes contre sept octaves : 531441 / 524288
  P.NOMS_QUINTES = ['do', 'sol', 'ré', 'la', 'mi', 'si', 'fa dièse', 'do dièse', 'sol dièse', 'ré dièse', 'la dièse', 'mi dièse', 'presque do'];
  P.escalier = function (k) { return Math.pow(k, 12); };                   // douze pas égaux de rapport k
  P.NOTES = ['do', 'do dièse', 'ré', 'ré dièse', 'mi', 'fa', 'fa dièse', 'sol', 'sol dièse', 'la', 'la dièse', 'si'];
  // les gammes, en centièmes de demi-ton depuis le do. Les quarts de ton du Rast sont une écriture : chaque musicien les place à l'oreille
  P.GAMMES = [
    { id: 'cinq', nom: 'Cinq notes', ou: 'Bhupali, en Inde', c: [0, 200, 400, 700, 900], dit: 'Cinq notes seulement. On en trouve presque partout dans le monde. En Inde, le raga Bhupali les emploie.' },
    { id: 'majeure', nom: 'Sept notes', ou: 'la gamme majeure', c: [0, 200, 400, 500, 700, 900, 1100], dit: 'Do ré mi fa sol la si : la gamme majeure, celle de beaucoup de tes chansons.' },
    { id: 'bhairav', nom: 'Bhairav', ou: 'un raga de l’Inde', c: [0, 100, 400, 500, 700, 800, 1100], dit: 'Bhairav, un raga de l’Inde. Le ré et le la sont plus bas : écoute les grands sauts.' },
    { id: 'rast', nom: 'Rast', ou: 'un maqam arabe', c: [0, 200, 350, 500, 700, 900, 1050], dit: 'Rast, un maqam de la musique arabe. Deux notes tombent entre les touches du piano.' }
  ];
  P.gamme = function (id) { return P.GAMMES.filter(function (g) { return g.id === id; })[0]; };
  P.note = function (cents) { return P.DO * Math.pow(2, cents / 1200); };
  P.hz = function (m) { return 440 * Math.pow(DEMI, m - 69); };            // numéro de touche du piano (69 : le la)

  /* ---------- les voix : les notes de chaque voix, en numéros de touches. Des repères, pas des barrières ---------- */
  P.VOIX = [{ id: 'soprano', nom: 'Soprano', de: 60, a: 84 }, { id: 'mezzo', nom: 'Mezzo', de: 57, a: 81 }, { id: 'alto', nom: 'Alto', de: 53, a: 77 }, { id: 'tenor', nom: 'Ténor', de: 48, a: 72 }, { id: 'baryton', nom: 'Baryton', de: 45, a: 69 }, { id: 'basse', nom: 'Basse', de: 40, a: 64 }];
  P.chantent = function (m) { return P.VOIX.filter(function (v) { return m >= v.de && m <= v.a; }).map(function (v) { return v.id; }); };
  P.nomNote = function (m) { return P.NOTES[m % 12]; };

  /* ---------- mesurer un son, sans croire ce qui est écrit : la période où l'onde se ressemble le plus à elle-même ---------- */
  P.mesurer = function (s, taux, mini, maxi) {
    var n = s.length, a = Math.max(2, Math.floor(taux / maxi)), b = Math.min(n >> 1, Math.ceil(taux / mini)), d = [], i, k, x, cumul = 0, W = n - b - 1;
    for (k = 1; k <= b + 1; k++) { x = 0; for (i = 0; i < W; i++) { var e = s[i] - s[i + k]; x += e * e; } cumul += x; d[k] = cumul ? x * k / cumul : 1; }
    for (k = a; k <= b; k++) if (d[k] < 0.12) { while (k < b && d[k + 1] < d[k]) k++; var p = d[k - 1], q = d[k], r = d[k + 1], y = p + r - 2 * q; return taux / (k + (y ? (p - r) / (2 * y) : 0)); }
    return 0;
  };
  if (typeof module !== 'undefined') module.exports = P; else window.Physique = P;
})();
