/* Le calcul de chaque joueur : ce qu'il sait déjà, ce qu'il apprend, et ce que vaut une réponse.
 *   <script src="../joueurs/calcul.js"></script>  après joueurs.js
 *
 * Les savoirs vont de « compter jusqu'à 5 » aux dérivées (fin du lycée). L'âge ne ferme aucune porte : dès qu'un savoir tient, ceux qui s'appuient dessus arrivent.
 * Toutes les réponses sont des nombres : entier, décimal, négatif ou fraction (q.touches dit les touches utiles en plus des chiffres).
 * Pour chacun, m (0 à 1) dit à quel point il est su :
 *   au départ, m vient du niveau de l'enfant (joueurs.js, « le niveau ») ; une réponse juste le monte (plus si elle est rapide), une erreur le baisse ; réussir 45 + 56 fait aussi monter 6 + 5.
 * Une réponse juste rapporte de 0 à 5 points : 5 × (1 − h)^1,3, où h est le plus haut niveau déjà atteint. Un calcul maîtrisé ne rapporte donc plus rien,
 * et se tromper exprès pour regagner ne sert à rien. Après trois semaines sans y revenir, h baisse un peu : réviser rapporte de nouveau.
 * Une erreur ne coûte rien quand on apprend, 1 à 3 points quand le calcul était censé être su (1 au plus avant 6 ans).
 *
 * Gardé dans joueurs-savoirs-ID : { s: { savoir: [m, h, jour, justes, erreurs] }, r: dernières questions, e: série en cours, f: réponses justes d'affilée }. */
(function (monde) {
  'use strict';
  var J = monde.Joueurs, CLE = 'joueurs-savoirs-';
  function r(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
  function parmi(l) { return l[Math.floor(Math.random() * l.length)]; }
  function op(a, o, b) { return { a: a, o: o, b: b }; }
  function jusqua(f, ok) { for (var i = 0, x; i < 400; i++) { x = f(); if (ok(x.a, x.b)) return x; } return x; }
  var u = function (n) { return n % 10; };
  // identifiant, nom, âge où il s'apprend d'habitude (programmes des cycles 1 à 3, arrondis), savoirs d'avant, tirage
  var SAVOIRS = [
    ['compte5', 'Compter jusqu’à 5', 3.2, '', function () { return { q: 'compte', n: r(1, 5) }; }],
    ['compte10', 'Compter jusqu’à 10', 4.3, 'compte5', function () { return { q: 'compte', n: r(5, 10) }; }],
    ['apres10', 'Le nombre qui suit, jusqu’à 10', 4.6, 'compte10', function () { return { q: 'apres', n: r(2, 9) }; }],
    ['plus5', 'Additions jusqu’à 5', 4.4, 'compte5', function () { return jusqua(function () { return op(r(1, 4), '+', r(1, 4)); }, function (a, b) { return a + b <= 5; }); }],
    ['moins5', 'Soustractions jusqu’à 5', 4.9, 'plus5', function () { var a = r(2, 5); return op(a, '−', r(1, a - 1)); }],
    ['plus10', 'Additions jusqu’à 10', 5.4, 'plus5 compte10', function () { return jusqua(function () { return op(r(2, 8), '+', r(1, 8)); }, function (a, b) { return a + b > 5 && a + b <= 10; }); }],
    ['moins10', 'Soustractions jusqu’à 10', 5.8, 'moins5 plus10', function () { var a = r(6, 10); return op(a, '−', r(1, a - 1)); }],
    ['dix', '10 plus un nombre', 5.9, 'plus10', function () { return op(10, '+', r(1, 9)); }],
    ['ami10', 'Compléter à 10', 6, 'plus10', function () { return { q: 'trou', a: r(1, 9), b: 10 }; }],
    ['double', 'Les doubles', 6.1, 'plus10', function () { var a = r(5, 10); return op(a, '+', a); }],
    ['apres100', 'Le nombre qui suit, jusqu’à 100', 6.2, 'apres10', function () { return { q: 'apres', n: parmi([r(11, 98), r(1, 9) * 10 + 9]) }; }],
    ['plus20', 'Additions comme 12 + 5', 6.2, 'dix', function () { return jusqua(function () { return op(r(11, 17), '+', r(2, 8)); }, function (a, b) { return u(a) + b < 10; }); }],
    ['passe', 'Additions comme 8 + 5', 6.4, 'ami10', function () { return jusqua(function () { return op(r(3, 9), '+', r(3, 9)); }, function (a, b) { return a + b > 10 && a !== b; }); }],
    ['dizaines', 'Additions de dizaines', 6.5, 'plus10', function () { return jusqua(function () { return op(r(1, 8) * 10, '+', r(1, 8) * 10); }, function (a, b) { return a + b <= 100; }); }],
    ['moins20', 'Soustractions comme 17 − 4', 6.6, 'moins10 plus20', function () { return jusqua(function () { return op(r(12, 19), '−', r(2, 8)); }, function (a, b) { return u(a) >= b; }); }],
    ['moinsdiz', 'Soustractions de dizaines', 6.7, 'moins10 dizaines', function () { var a = r(3, 10); return op(a * 10, '−', r(1, a - 1) * 10); }],
    ['plus1', 'Additions comme 43 + 5', 6.8, 'plus20', function () { return jusqua(function () { return op(r(21, 97), '+', r(2, 8)); }, function (a, b) { return u(a) && u(a) + b < 10; }); }],
    ['moinspasse', 'Soustractions comme 13 − 5', 6.9, 'moins20 passe', function () { return jusqua(function () { return op(r(11, 18), '−', r(3, 9)); }, function (a, b) { return u(a) < b; }); }],
    ['moitie', 'Les moitiés', 7, 'double', function () { return { q: 'moitie', n: r(3, 25) * 2 }; }],
    ['plus1r', 'Additions comme 47 + 6', 7, 'plus1 passe', function () { return jusqua(function () { return op(r(15, 89), '+', r(3, 9)); }, function (a, b) { return u(a) + b > 10; }); }],
    ['plusdiz', 'Additions comme 45 + 30', 7, 'dizaines plus1', function () { return jusqua(function () { return op(r(11, 79), '+', r(1, 8) * 10); }, function (a, b) { return u(a) && a + b < 100; }); }],
    ['plus2', 'Additions comme 45 + 23', 7.2, 'plusdiz', function () { return jusqua(function () { return op(r(12, 76), '+', r(12, 76)); }, function (a, b) { return u(a) && u(b) && u(a) + u(b) < 10 && a + b < 100; }); }],
    ['trou20', 'Le nombre qui manque', 7.3, 'passe moins20', function () { var a = r(3, 9); return { q: 'trou', a: a, b: r(11, a + 9) }; }],
    ['fois2', 'La table de 2', 7.2, 'double', function () { return op(2, '×', r(2, 10)); }],
    ['moins1r', 'Soustractions comme 52 − 7', 7.4, 'moinspasse', function () { return jusqua(function () { return op(r(21, 95), '−', r(3, 9)); }, function (a, b) { return u(a) < b; }); }],
    ['fois510', 'Les tables de 5 et de 10', 7.4, 'fois2', function () { return op(parmi([5, 5, 10]), '×', r(2, 10)); }],
    ['moins2', 'Soustractions comme 58 − 23', 7.5, 'moinsdiz moins20', function () { return jusqua(function () { return op(r(34, 99), '−', r(11, 80)); }, function (a, b) { return a - b > 9 && u(b) && u(a) >= u(b); }); }],
    ['plus2r', 'Additions comme 45 + 56', 7.6, 'plus2 plus1r', function () { return jusqua(function () { return op(r(15, 89), '+', r(15, 89)); }, function (a, b) { return u(a) + u(b) > 10; }); }],
    ['ami100', 'Compléter à 100', 7.9, 'ami10 plus2r', function () { return { q: 'trou', a: jusqua(function () { return { a: r(11, 95) }; }, function (a) { return u(a); }).a, b: 100 }; }],
    ['fois34', 'Les tables de 3 et de 4', 7.9, 'fois510', function () { return op(r(3, 4), '×', r(3, 9)); }],
    ['moins2r', 'Soustractions comme 62 − 35', 8, 'moins2 moins1r', function () { return jusqua(function () { return op(r(31, 98), '−', r(13, 79)); }, function (a, b) { return a - b > 4 && u(a) < u(b); }); }],
    ['plus3', 'Additions comme 236 + 48', 8.2, 'plus2r', function () { return op(r(112, 789), '+', r(15, 199)); }],
    ['partage', 'Diviser par 2, 5 ou 10', 8.3, 'fois510 moitie', function () { var b = parmi([2, 5, 10]); return op(b * r(2, 10), '÷', b); }],
    ['fois69', 'Les tables de 6 à 9', 8.6, 'fois34', function () { return op(r(6, 9), '×', r(3, 9)); }],
    ['foisdix', 'Multiplier par 10 et par 100', 8.6, 'fois510', function () { return op(r(12, 99), '×', parmi([10, 100])); }],
    ['moins3', 'Soustractions comme 432 − 158', 8.9, 'moins2r plus3', function () { return jusqua(function () { return op(r(203, 950), '−', r(48, 700)); }, function (a, b) { return a - b > 20 && u(a) < u(b); }); }],
    ['divise', 'Diviser avec les tables', 9, 'fois69 partage', function () { var b = r(3, 9); return op(b * r(3, 9), '÷', b); }],
    ['fois21', 'Multiplications comme 34 × 6', 9.1, 'fois69 plus2r', function () { return op(r(13, 89), '×', r(3, 9)); }],
    ['part', 'Un quart, un tiers, trois quarts', 9.5, 'divise', function () { var f = parmi([[1, 2], [1, 3], [1, 4], [3, 4], [2, 3], [1, 5]]); return { q: 'part', h: f[0], b: f[1], n: f[1] * r(2, 12) }; }],
    ['plus4', 'Additions de grands nombres', 9.4, 'plus3', function () { return op(r(1200, 8900), '+', r(350, 4900)); }],
    ['divise2', 'Divisions comme 96 ÷ 4', 10, 'divise fois21', function () { var b = r(3, 9); return op(b * r(12, 45), '÷', b); }],
    ['fois22', 'Multiplications comme 24 × 13', 10.3, 'fois21 foisdix', function () { return op(r(12, 49), '×', r(11, 39)); }],
    ['decimal', 'Additions comme 2,5 + 1,7', 10.4, 'plus2r plus3', function () { return jusqua(function () { return { a: r(11, 99) / 10, o: '+', b: r(11, 99) / 10 }; }, function (a, b) { return a % 1 && b % 1; }); }],
    ['decimalm', 'Soustractions comme 6,2 − 1,8', 10.8, 'decimal moins2r', function () { return jusqua(function () { var b = r(11, 60), a = b + r(5, 60); return { a: a / 10, o: '−', b: b / 10 }; }, function (a, b) { return a % 1 && b % 1; }); }],
    ['priorite', 'Calculs comme 3 + 4 × 5', 11, 'fois69', function () { return { q: 'priorite', a: r(2, 30), b: r(2, 9), c: r(3, 9) }; }],
    ['pourcent', '10 %, 25 % ou 50 %', 11.3, 'part foisdix', function () { var p = parmi([10, 20, 25, 50]); return { q: 'pourcent', p: p, n: (p === 25 ? 4 : p === 50 ? 2 : 10) * r(2, 20) }; }],
    ['negatif', 'Les nombres négatifs', 12, 'moins2r priorite', function () { var a = r(2, 12); return op(a, '−', a + r(1, 12)); }],
    // ---------- au-delà du primaire : la question est écrite en entier par le tirage (texte, début de la réponse, réponse, méthode) ----------
    ['fracmeme', 'Additions comme 2/7 + 3/7', 10.1, 'part', function () { var d = r(5, 12), a = r(1, d - 2), b = r(1, d - 1 - a), m = Math.random() < 0.4; return m ? fraction(a + b, d, '−', b, d) : fraction(a, d, '+', b, d); }],
    ['fraceg', 'Fractions égales', 10.3, 'part', function () { var f = parmi([[1, 2], [1, 3], [2, 3], [1, 4], [3, 4], [2, 5], [3, 5], [4, 5], [5, 6], [3, 8]]), k = r(2, 6); return { trou: 1, texte: f[0] + '/' + f[1] + ' = ?/' + f[1] * k, oral: parler(f[0] + '/' + f[1]) + ' égale combien sur ' + f[1] * k + ' ?', bon: f[0] * k, aide: 'En bas, ' + f[1] + ' × ' + k + ' = ' + f[1] * k + '. En haut, on fait pareil : ' + f[0] + ' × ' + k + ' = ' + f[0] * k + '.' }; }],
    ['foisdec', 'Décimaux fois 10, divisés par 10', 10.9, 'decimal foisdix', function () { var m = Math.random() < 0.5, k = parmi([10, 100]), a = m ? jusqua(function () { return { a: r(105, 999) }; }, function (x) { return x % 10; }).a / 100 : r(12, 999), v = net(m ? a * k : a / k); return { texte: fr(a) + (m ? ' × ' : ' ÷ ') + k, bon: v, aide: 'Chaque chiffre vaut ' + k + ' fois ' + (m ? 'plus' : 'moins') + ' : ' + fr(a) + (m ? ' × ' : ' ÷ ') + k + ' = ' + fr(v) + '.' }; }],
    ['foisdec2', 'Multiplications comme 2,4 × 3', 11.2, 'decimal fois21', function () { var a = jusqua(function () { return { a: r(12, 98) }; }, function (x) { return x % 10; }).a, b = r(3, 9); return { texte: fr(a / 10) + ' × ' + b, bon: net(a * b / 10), aide: a + ' dixièmes × ' + b + ' = ' + a * b + ' dixièmes. Donc ' + fr(a / 10) + ' × ' + b + ' = ' + fr(a * b / 10) + '.' }; }],
    ['prop', 'La proportionnalité', 11.5, 'divise fois21', function () { var x = parmi([['cahiers', 2, 5], ['stylos', 2, 4], ['billets de manège', 3, 6], ['livres', 6, 9], ['paquets de cartes', 3, 8]]), p = r(x[1], x[2]), a = r(2, 6), b = jusqua(function () { return { a: r(3, 12) }; }, function (n) { return n !== a; }).a; return { texte: a + ' ' + x[0] + ' coûtent ' + a * p + ' €.', suite: b + ' ' + x[0] + ' coûtent ', unite: '€', oral: a + ' ' + x[0] + ' coûtent ' + a * p + ' euros. Combien coûtent ' + b + ' ' + x[0] + ' ?', bon: b * p, aide: 'Un seul coûte ' + a * p + ' ÷ ' + a + ' = ' + p + ' €. Donc ' + b + ' × ' + p + ' = ' + b * p + ' €.' }; }],
    ['parenth', 'Calculs avec des parenthèses', 11.8, 'priorite', function () { var a = r(3, 9), b = r(2, 15), c = r(2, 9), m = Math.random() < 0.5, d = b + c; return m ? { texte: a + ' × (' + b + ' + ' + c + ')', bon: a * d, aide: 'Les parenthèses d’abord : ' + b + ' + ' + c + ' = ' + d + ', puis ' + a + ' × ' + d + ' = ' + a * d + '.' } : { texte: '(' + d + ' − ' + c + ') × ' + a, bon: b * a, aide: 'Les parenthèses d’abord : ' + d + ' − ' + c + ' = ' + b + ', puis ' + b + ' × ' + a + ' = ' + b * a + '.' }; }],
    ['pourcent2', 'Pourcentages comme 35 % de 80', 12.2, 'pourcent foisdec', function () { var p = parmi([5, 15, 30, 35, 40, 45, 60, 65, 70, 80, 90]), n = 20 * r(2, 15), v = n * p / 100; return { texte: p + ' % de ' + n, oral: 'Combien font ' + p + ' pour cent de ' + n + ' ?', bon: v, aide: 'On multiplie par ' + p + ' et on divise par 100 : ' + n + ' × ' + p + ' = ' + fr(n * p) + ', puis ' + fr(n * p) + ' ÷ 100 = ' + v + '.' }; }],
    ['carre', 'Les carrés et les cubes', 12.3, 'fois69 fois21', function () { var c = Math.random() < 0.3, a = c ? parmi([2, 3, 4, 5, 10]) : r(3, 12), v = c ? a * a * a : a * a; return { texte: a + (c ? '³' : '²'), oral: 'Combien fait ' + a + (c ? ' au cube ?' : ' au carré ?'), bon: v, aide: a + (c ? '³ = ' + a + ' × ' + a + ' × ' : '² = ' + a + ' × ') + a + ' = ' + fr(v) + '.' }; }],
    ['valeur', 'Calculer avec une lettre', 12.4, 'priorite', function () { var x = r(2, 9), a = r(2, 9), b = r(1, 15), m = r(0, 2); if (m === 1) b += a * x; return m === 0 ? lettre(x, a + 'x + ' + b, a * x + b, a + ' × ' + x + ' + ' + b + ' = ' + a * x + ' + ' + b) : m === 1 ? lettre(x, b + ' − ' + a + 'x', b - a * x, b + ' − ' + a + ' × ' + x + ' = ' + b + ' − ' + a * x) : lettre(x, a + '(x + ' + b + ')', a * (x + b), a + ' × (' + x + ' + ' + b + ') = ' + a + ' × ' + (x + b)); }],
    ['relplus', 'Additions avec des négatifs', 12.5, 'negatif', function () { var x = jusqua(function () { return { a: r(-15, 15), b: r(-15, 15) }; }, function (a, b) { return a && b && a + b && (a < 0 || b < 0); }), a = x.a, b = x.b, v = a + b, A = Math.abs(a), B = Math.abs(b), g = Math.max(A, B), p = Math.min(A, B); return { texte: fr(a) + ' + ' + rel(b), bon: v, aide: a < 0 && b < 0 ? 'Deux nombres négatifs : on ajoute ' + A + ' + ' + B + ' = ' + (A + B) + ' et on garde le signe moins : ' + fr(v) + '.' : 'Signes contraires : ' + g + ' − ' + p + ' = ' + (g - p) + ', avec le signe de ' + fr(A > B ? a : b) + '. Résultat : ' + fr(v) + '.' }; }],
    ['fracdif', 'Additions comme 1/2 + 1/3', 12.6, 'fraceg fracmeme', function () { var x = jusqua(function () { return { a: r(2, 8), b: r(2, 8) }; }, function (a, b) { return a !== b && ppcm(a, b) <= 30; }), a = r(1, x.a - 1), b = r(1, x.b - 1); if (Math.random() < 0.35 && a * x.b > b * x.a) return fraction(a, x.a, '−', b, x.b); return fraction(a, x.a, '+', b, x.b); }],
    ['eq1', 'Équations comme x + 7 = 15', 12.7, 'valeur moins2r divise', function () { var x = r(2, 15), a = r(2, 9), m = r(0, 2); return m === 0 ? equation('x + ' + a + ' = ' + (x + a), x, 'On enlève ' + a + ' des deux côtés : x = ' + (x + a) + ' − ' + a + ' = ' + x + '.') : m === 1 ? equation('x − ' + a + ' = ' + x, x + a, 'On ajoute ' + a + ' des deux côtés : x = ' + x + ' + ' + a + ' = ' + (x + a) + '.') : equation(a + 'x = ' + a * x, x, 'On divise les deux côtés par ' + a + ' : x = ' + a * x + ' ÷ ' + a + ' = ' + x + '.'); }],
    ['proba1', 'Les probabilités', 12.8, 'fracmeme', function () { var a, b, k; if (Math.random() < 0.3) { k = r(1, 5); return probabilite('On lance un dé à 6 faces.', 'un nombre plus grand que ' + k, 6 - k, 6, (6 - k) + (k === 5 ? ' face' : ' faces') + ' sur 6 : '); } a = r(2, 7); b = r(2, 7); return probabilite('Un sac : ' + a + ' boules rouges et ' + b + ' boules bleues.', 'une boule rouge', a, a + b, a + ' boules rouges sur ' + a + ' + ' + b + ' = ' + (a + b) + ' boules : '); }],
    ['relmoins', 'Soustractions avec des négatifs', 12.9, 'relplus', function () { var x = jusqua(function () { return { a: r(-12, 12), b: r(-12, 12) }; }, function (a, b) { return a && b && a !== b && (a < 0 || b < 0); }), a = x.a, b = x.b; return { texte: fr(a) + ' − ' + rel(b), bon: a - b, aide: 'Enlever ' + fr(b) + ', c’est ajouter ' + fr(-b) + ' : ' + fr(a) + ' + ' + rel(-b) + ' = ' + fr(a - b) + '.' }; }],
    ['puiss', 'Les puissances', 13.2, 'carre', function () { var f = parmi([[2, 4], [2, 5], [2, 6], [2, 7], [3, 3], [3, 4], [4, 3], [5, 3], [10, 4], [10, 5], [10, 3], [6, 3]]), v = Math.pow(f[0], f[1]); return { texte: f[0] + haut(f[1]), bon: v, aide: f[0] + haut(f[1]) + ' = ' + Array(f[1] + 1).join('×' + f[0]).slice(1).replace(/×/g, ' × ') + ' = ' + fr(v) + '.' }; }],
    ['relfois', 'Multiplier et diviser des négatifs', 13.3, 'relmoins fois69 divise', function () { var x = jusqua(function () { return { a: r(-9, 9), b: r(-9, 9) }; }, function (a, b) { return Math.abs(a) > 1 && Math.abs(b) > 1 && (a < 0 || b < 0); }), a = x.a, b = x.b, d = Math.random() < 0.35, g = d ? a * b : a, v = d ? a : a * b; return { texte: fr(g) + (d ? ' ÷ ' : ' × ') + rel(b), bon: v, aide: (g < 0 && b < 0 ? 'Deux signes moins : le résultat est positif. ' : 'Un seul signe moins : le résultat est négatif. ') + Math.abs(g) + (d ? ' ÷ ' : ' × ') + Math.abs(b) + ' = ' + Math.abs(v) + ', donc ' + fr(v) + '.' }; }],
    ['racine', 'Les racines carrées', 13.4, 'carre', function () { var a = parmi([r(2, 12), r(2, 12), r(2, 12), 20, 30, 50, 15]); return { texte: '√' + a * a, oral: 'Quelle est la racine carrée de ' + a * a + ' ?', bon: a, aide: 'On cherche le nombre positif dont le carré est ' + fr(a * a) + ' : ' + a + ' × ' + a + ' = ' + fr(a * a) + ', donc ' + a + '.' }; }],
    ['fracfois', 'Multiplier des fractions', 13.4, 'fracdif', function () { var x = propre(), y = propre(); return fraction(x[0], x[1], '×', y[0], y[1]); }],
    ['dev', 'Développer comme 3(x + 4)', 13.5, 'valeur parenth', function () { var a = r(2, 9), b = r(2, 9), s = parmi([' + ', ' − ']); return { trou: 1, texte: a + '(x' + s + b + ') = ' + a + 'x' + s + '?', bon: a * b, aide: 'On multiplie chaque terme par ' + a + ' : ' + a + ' × x = ' + a + 'x et ' + a + ' × ' + b + ' = ' + a * b + '.' }; }],
    ['valeur2', 'Remplacer une lettre par un négatif', 13.6, 'valeur relfois carre', function () { var x = -r(2, 9), a = r(2, 6), b = r(1, 12), m = r(0, 2); return m === 0 ? lettre(x, a + 'x + ' + b, a * x + b, a + ' × ' + rel(x) + ' + ' + b + ' = ' + fr(a * x) + ' + ' + b) : m === 1 ? lettre(x, 'x² − ' + b, x * x - b, rel(x) + '² − ' + b + ' = ' + x * x + ' − ' + b) : lettre(x, b + ' − ' + a + 'x', b - a * x, b + ' − ' + a + ' × ' + rel(x) + ' = ' + b + ' + ' + -a * x); }],
    ['eq2', 'Équations comme 3x + 5 = 20', 13.7, 'eq1', function () { var x = r(2, 12), a = r(2, 9), b = r(1, 15), p = Math.random() < 0.6; return equation(a + 'x' + (p ? ' + ' : ' − ') + b + ' = ' + (p ? a * x + b : a * x - b), x, (p ? 'On enlève ' : 'On ajoute ') + b + ' : ' + a + 'x = ' + a * x + '. On divise par ' + a + ' : x = ' + x + '.'); }],
    ['pyth', 'Le théorème de Pythagore', 13.8, 'racine', function () { var f = triplet(); return { texte: 'Triangle rectangle. Côtés de l’angle droit : ' + f[0] + ' cm et ' + f[1] + ' cm.', suite: 'Hypoténuse = ', unite: 'cm', oral: 'Un triangle rectangle a deux côtés de l’angle droit de ' + f[0] + ' et ' + f[1] + ' centimètres. Combien mesure l’hypoténuse ?', bon: f[2], aide: f[0] + '² + ' + f[1] + '² = ' + f[0] * f[0] + ' + ' + f[1] * f[1] + ' = ' + f[2] * f[2] + ', et √' + f[2] * f[2] + ' = ' + f[2] + '.' }; }],
    ['puissprod', 'Multiplier des puissances', 13.8, 'puiss', function () { var a = parmi([2, 3, 5, 7, 10]), n = r(2, 6), m = r(2, 6), d = Math.random() < 0.35; return { texte: a + haut(d ? n + m : n) + (d ? ' ÷ ' : ' × ') + a + haut(m) + ' = ' + a + 'ⁿ', suite: 'n = ', bon: d ? n : n + m, aide: d ? 'On enlève les facteurs en trop : ' + (n + m) + ' − ' + m + ' = ' + n + '.' : 'On compte tous les facteurs : ' + n + ' + ' + m + ' = ' + (n + m) + '.' }; }],
    ['fracdiv', 'Diviser des fractions', 13.9, 'fracfois', function () { var x = propre(), y = propre(); return fraction(x[0], x[1], '÷', y[0], y[1]); }],
    ['puissneg', 'Puissances de 10 négatives', 13.9, 'puiss foisdec', function () { var n = r(1, 3), k = parmi([1, r(2, 9), r(2, 9)]), v = net(k / Math.pow(10, n)), d = fr(net(1 / Math.pow(10, n))); return { texte: (k > 1 ? k + ' × ' : '') + '10' + haut(-n), bon: v, aide: '10' + haut(-n) + ' = 1 ÷ ' + fr(Math.pow(10, n)) + ' = ' + d + (k > 1 ? ', donc ' + k + ' × 10' + haut(-n) + ' = ' + fr(v) : '') + '.' }; }],
    ['pyth2', 'Pythagore : trouver un côté', 14, 'pyth', function () { var f = triplet(); return { texte: 'Triangle rectangle. Hypoténuse : ' + f[2] + ' cm. Un côté : ' + f[0] + ' cm.', suite: 'Autre côté = ', unite: 'cm', oral: 'Un triangle rectangle a une hypoténuse de ' + f[2] + ' centimètres et un côté de ' + f[0] + ' centimètres. Combien mesure l’autre côté ?', bon: f[1], aide: f[2] + '² − ' + f[0] + '² = ' + f[2] * f[2] + ' − ' + f[0] * f[0] + ' = ' + f[1] * f[1] + ', et √' + f[1] * f[1] + ' = ' + f[1] + '.' }; }],
    ['eq3', 'Équations comme 5x + 3 = 2x + 15', 14.2, 'eq2 relfois', function () { var x = jusqua(function () { return { a: r(-9, 9) }; }, function (v) { return v; }).a, c = r(2, 5), e = r(2, 5), a = c + e, b = r(1, 12), d = e * x + b; return equation(a + 'x + ' + b + ' = ' + c + 'x' + plus(d), x, 'On enlève ' + c + 'x : ' + e + 'x + ' + b + ' = ' + fr(d) + '. On enlève ' + b + ' : ' + e + 'x = ' + fr(e * x) + '. On divise par ' + e + ' : x = ' + fr(x) + '.'); }],
    ['evol', 'Augmenter ou baisser d’un pourcentage', 14.3, 'pourcent2', function () { var p = parmi([5, 10, 15, 20, 25, 30, 40]), n = 20 * r(2, 15), h = Math.random() < 0.5, d = n * p / 100, v = h ? n + d : n - d; return { texte: 'Un prix de ' + n + ' € ' + (h ? 'augmente' : 'baisse') + ' de ' + p + ' %.', suite: 'Nouveau prix = ', unite: '€', oral: 'Un prix de ' + n + ' euros ' + (h ? 'augmente' : 'baisse') + ' de ' + p + ' pour cent. Quel est le nouveau prix ?', bon: v, aide: p + ' % de ' + n + ' = ' + d + ', puis ' + n + (h ? ' + ' : ' − ') + d + ' = ' + v + '. C’est aussi ' + n + ' × ' + fr(h ? 1 + p / 100 : 1 - p / 100) + '.' }; }],
    ['affine', 'L’image par une fonction', 14.4, 'valeur2', function () { var a = parmi([-5, -4, -3, -2, 2, 3, 4, 5, 6]), b = parmi([-9, -7, -4, -1, 1, 3, 6, 8]), x = parmi([-5, -3, -2, 2, 3, 4, 6, 8]); return { texte: 'f(x) = ' + coef(a, 'x') + plus(b), suite: 'f(' + fr(x) + ') = ', bon: a * x + b, aide: 'On remplace x par ' + fr(x) + ' : ' + fr(a) + ' × ' + rel(x) + plus(b) + ' = ' + fr(a * x) + plus(b) + ' = ' + fr(a * x + b) + '.' }; }],
    ['ident', 'Développer comme (x + 5)²', 14.5, 'dev carre', function () { var a = r(2, 12), s = parmi([' + ', ' − ']); return { trou: 1, texte: '(x' + s + a + ')² = x²' + s + '?x + ' + a * a, bon: 2 * a, aide: 'On trouve deux fois ' + a + ' × x : 2 × ' + a + ' = ' + 2 * a + '. Donc (x' + s + a + ')² = x²' + s + 2 * a + 'x + ' + a * a + '.' }; }],
    ['antec', 'L’antécédent par une fonction', 14.6, 'affine eq3', function () { var a = r(2, 7), b = parmi([-9, -6, -5, -2, 1, 3, 4, 7]), x = parmi([-6, -4, -3, -1, 2, 3, 5, 7, 8]), v = a * x + b; return { texte: 'f(x) = ' + a + 'x' + plus(b) + ' et f(x) = ' + fr(v), suite: 'x = ', bon: x, aide: 'On résout ' + a + 'x' + plus(b) + ' = ' + fr(v) + ' : ' + a + 'x = ' + fr(a * x) + ', donc x = ' + fr(x) + '.' }; }],
    ['proba2', 'Deux tirages de suite', 14.7, 'proba1 fracfois', function () { var a, b, k; if (Math.random() < 0.4) { k = r(2, 4); return probabilite('On lance une pièce ' + k + ' fois.', k + ' fois pile', 1, Math.pow(2, k), 'On compte tous les cas : ' + Array(k + 1).join('×2').slice(1).replace(/×/g, ' × ') + ' = ' + Math.pow(2, k) + '. Un seul convient : '); } a = r(1, 4); b = r(2, 5); return probabilite('Un sac : ' + a + (a > 1 ? ' boules rouges' : ' boule rouge') + ' et ' + b + ' boules bleues. On tire, on remet, on tire encore.', '2 rouges', a * a, (a + b) * (a + b), 'On multiplie : ' + a + '/' + (a + b) + ' × ' + a + '/' + (a + b) + ' = '); }],
    ['x2a', 'Équations comme x² = 49', 14.8, 'racine eq2', function () { var a = r(2, 13), b = parmi([0, r(1, 20)]), n = Math.random() < 0.5; return { texte: 'x²' + (b ? ' + ' + b : '') + ' = ' + (a * a + b), suite: (n ? 'Solution négative' : 'Solution positive') + ' : x = ', oral: 'Quelle est la solution ' + (n ? 'négative' : 'positive') + ' de l’équation ' + parler('x²' + (b ? ' + ' + b : '') + ' = ' + (a * a + b)) + ' ?', bon: n ? -a : a, aide: (b ? 'On enlève ' + b + ' : x² = ' + a * a + '. ' : '') + 'Deux nombres ont pour carré ' + a * a + ' : ' + a + ' et −' + a + '.' }; }],
    ['pnul', 'Équations comme (x − 3)(x + 5) = 0', 14.9, 'eq3', function () { var x = jusqua(function () { return { a: r(-9, 9), b: r(-9, 9) }; }, function (a, b) { return a && b && a !== b; }), g = Math.max(x.a, x.b); return { texte: '(x' + plus(-x.a) + ')(x' + plus(-x.b) + ') = 0', suite: 'Plus grande solution : x = ', oral: 'Quelle est la plus grande solution de l’équation ' + parler('(x' + plus(-x.a) + ')(x' + plus(-x.b) + ') = 0') + ' ?', bon: g, aide: 'Un produit est nul si un facteur est nul : x = ' + fr(x.a) + ' ou x = ' + fr(x.b) + '. La plus grande est ' + fr(g) + '.' }; }],
    ['pente', 'Le coefficient d’une fonction affine', 15.3, 'antec', function () { var a = parmi([-4, -3, -2, 2, 3, 4, 5, 6]), b = r(-6, 6), x = r(-2, 3), e = r(2, 4), y = a * x + b, z = a * (x + e) + b; return { texte: 'f(x) = ax + b, f(' + fr(x) + ') = ' + fr(y) + ' et f(' + fr(x + e) + ') = ' + fr(z), suite: 'a = ', bon: a, aide: 'Quand x augmente de ' + e + ', f(x) change de ' + fr(z - y) + '. Donc a = ' + fr(z - y) + ' ÷ ' + e + ' = ' + fr(a) + '.' }; }],
    ['suitear', 'Les suites arithmétiques', 16.2, 'antec', function () { var u1 = r(-5, 12), d = parmi([-4, -3, -2, 2, 3, 4, 5, 6, 7]), k = r(8, 21), v = u1 + (k - 1) * d; return { texte: [0, 1, 2, 3].map(function (i) { return fr(u1 + i * d); }).join(' ; ') + ' ; …', suite: k + 'e terme = ', oral: 'Une suite commence par ' + parler([0, 1, 2, 3].map(function (i) { return fr(u1 + i * d); }).join(', ')) + '. Quel est le ' + k + 'e terme ?', bon: v, aide: 'On avance de ' + fr(d) + ' à chaque pas. Il y a ' + (k - 1) + ' pas : ' + fr(u1) + ' + ' + (k - 1) + ' × ' + rel(d) + ' = ' + fr(v) + '.' }; }],
    ['delta', 'Le discriminant', 16.3, 'x2a valeur2', function () { var a = r(1, 3), b = parmi([-7, -6, -5, -4, -3, 2, 3, 4, 5, 6, 7]), c = parmi([-5, -4, -3, -2, -1, 1, 2, 3, 4, 5, 6]), v = b * b - 4 * a * c; return { texte: coef(a, 'x²') + plus(b, 'x') + plus(c) + ' = 0', suite: 'Δ = ', oral: 'Quel est le discriminant de ' + parler(coef(a, 'x²') + plus(b, 'x') + plus(c)) + ' ?', bon: v, aide: 'Δ = b² − 4ac = ' + rel(b) + '² − 4 × ' + a + ' × ' + rel(c) + ' = ' + b * b + plus(-4 * a * c) + ' = ' + fr(v) + '.' }; }],
    ['suitegeo', 'Les suites géométriques', 16.4, 'suitear puiss', function () { var u1 = r(1, 6), q = parmi([2, 2, 3, 10]), k = q === 2 ? r(6, 9) : r(5, 6), p = Math.pow(q, k - 1); return { texte: [0, 1, 2].map(function (i) { return fr(u1 * Math.pow(q, i)); }).join(' ; ') + ' ; … (toujours × ' + q + ')', suite: k + 'e terme = ', oral: 'Une suite commence par ' + [0, 1, 2].map(function (i) { return u1 * Math.pow(q, i); }).join(', ') + '. On multiplie toujours par ' + q + '. Quel est le ' + k + 'e terme ?', bon: u1 * p, aide: 'Il y a ' + (k - 1) + ' pas : ' + u1 + ' × ' + q + haut(k - 1) + ' = ' + u1 + ' × ' + fr(p) + ' = ' + fr(u1 * p) + '.' }; }],
    ['second', 'Équations du second degré', 16.5, 'delta pnul', function () { var x = jusqua(function () { return { a: r(-6, 8), b: r(-6, 8) }; }, function (a, b) { return a > b && a + b && a * b; }), a = parmi([1, 1, 2]), b = -a * (x.a + x.b), c = a * x.a * x.b, d = b * b - 4 * a * c, s = Math.sqrt(d); return { texte: coef(a, 'x²') + plus(b, 'x') + plus(c) + ' = 0', suite: 'Plus grande solution : x = ', oral: 'Quelle est la plus grande solution de l’équation ' + parler(coef(a, 'x²') + plus(b, 'x') + plus(c) + ' = 0') + ' ?', bon: x.a, aide: 'Δ = ' + d + ' et √' + d + ' = ' + s + '. La plus grande : (' + fr(-b) + ' + ' + s + ') ÷ ' + 2 * a + ' = ' + fr(x.a) + '.' }; }],
    ['somme', 'Sommes comme 1 + 2 + … + 50', 16.6, 'suitear', function () { var n = r(10, 60); return { texte: '1 + 2 + 3 + … + ' + n, oral: 'Combien fait la somme de tous les nombres entiers de 1 à ' + n + ' ?', bon: n * (n + 1) / 2, aide: 'Le premier et le dernier font ' + (n + 1) + ', le deuxième et l’avant-dernier aussi : ' + n + ' × ' + (n + 1) + ' ÷ 2 = ' + fr(n * (n + 1) / 2) + '.' }; }],
    ['nbder', 'La dérivée d’un second degré', 16.7, 'affine ident', function () { var a = r(1, 5), b = parmi([-8, -5, -3, 2, 4, 6, 7]), c = r(1, 9), x = parmi([-4, -3, -2, 1, 2, 3, 4, 5]), v = 2 * a * x + b; return { texte: 'f(x) = ' + coef(a, 'x²') + plus(b, 'x') + plus(c), suite: 'f′(' + fr(x) + ') = ', bon: v, aide: 'La dérivée de x² est 2x : f′(x) = ' + 2 * a + 'x' + plus(b) + '. Donc f′(' + fr(x) + ') = ' + fr(2 * a * x) + plus(b) + ' = ' + fr(v) + '.' }; }],
    ['deriv3', 'La dérivée d’un troisième degré', 17, 'nbder puiss', function () { var a = r(1, 4), b = parmi([-9, -7, -4, 2, 3, 5, 8]), x = parmi([-3, -2, -1, 1, 2, 3]), v = 3 * a * x * x + b; return { texte: 'f(x) = ' + coef(a, 'x³') + plus(b, 'x'), suite: 'f′(' + fr(x) + ') = ', bon: v, aide: 'La dérivée de x³ est 3x² : f′(x) = ' + 3 * a + 'x²' + plus(b) + '. Donc f′(' + fr(x) + ') = ' + 3 * a * x * x + plus(b) + ' = ' + fr(v) + '.' }; }]
  ].map(function (x) { return { id: x[0], nom: x[1], age: x[2], avant: x[3] ? x[3].split(' ') : [], tire: x[4] }; });
  var PAR = {}; SAVOIRS.forEach(function (s) { PAR[s.id] = s; });

  // les touches utiles en plus des chiffres : les mêmes pour tout le savoir, pour ne pas trahir la réponse
  var TOUCHES = { decimal: ',', decimalm: ',', foisdec: ',', foisdec2: ',', puissneg: ',', negatif: '−' };
  'fracmeme fracdif fracfois fracdiv proba1 proba2'.split(' ').forEach(function (k) { TOUCHES[k] = '/'; });
  'relplus relmoins relfois valeur2 eq3 affine antec x2a pnul pente suitear delta second nbder deriv3'.split(' ').forEach(function (k) { TOUCHES[k] = '−'; });

  /* ---------- écrire et dire ---------- */
  function net(n) { return Math.round(n * 1e6) / 1e6; }
  function pgcd(a, b) { return b ? pgcd(b, a % b) : a; }
  function ppcm(a, b) { return a * b / pgcd(a, b); }
  function simple(n, d) { var g = pgcd(n, d); return d === g ? String(n / g) : n / g + '/' + d / g; }
  function haut(n) { return String(n).replace(/./g, function (c) { return c === '-' ? '⁻' : '⁰¹²³⁴⁵⁶⁷⁸⁹'.charAt(+c); }); }
  function rel(n) { return n < 0 ? '(' + fr(n) + ')' : fr(n); }                                   // un nombre après un signe
  function coef(a, x) { return a === 1 ? x : a === -1 ? '−' + x : fr(a) + x; }                    // un terme en tête
  function plus(b, x) { return (b < 0 ? ' − ' : ' + ') + (x ? coef(Math.abs(b), x) : fr(Math.abs(b))); }      // un terme qui suit
  function propre() { return parmi([[1, 2], [1, 3], [2, 3], [1, 4], [3, 4], [1, 5], [2, 5], [3, 5], [4, 5], [1, 6], [5, 6], [2, 7], [3, 7], [3, 8], [5, 8], [2, 9], [4, 9]]); }
  function triplet() { var f = parmi([[3, 4, 5], [5, 12, 13], [8, 15, 17], [7, 24, 25], [20, 21, 29]]), k = f[2] < 14 ? r(1, 3) : 1, i = r(0, 1); return [f[i] * k, f[1 - i] * k, f[2] * k]; }
  function lettre(x, expr, v, calcul) { return { texte: 'x = ' + fr(x), suite: expr + ' = ', oral: 'Si x vaut ' + parler(fr(x)) + ', combien vaut ' + parler(expr) + ' ?', bon: v, aide: 'On remplace x par ' + fr(x) + ' : ' + calcul + ' = ' + fr(v) + '.' }; }
  function equation(t, x, aide) { return { texte: t, suite: 'x = ', oral: 'Combien vaut x, si ' + parler(t) + ' ?', bon: x, aide: aide }; }
  function probabilite(t, quoi, n, d, aide) { var s = simple(n, d); return { texte: t, suite: 'Probabilité d’avoir ' + quoi + ' = ', oral: parler(t) + ' Quelle est la probabilité d’avoir ' + quoi + ' ?', bon: n / d, rep: s, aide: aide + n + '/' + d + (s !== n + '/' + d ? ' = ' + s : '') + '.' }; }
  function fraction(a, c, o, b, d) {
    var m = ppcm(c, d), n, k, t = a + '/' + c + ' ' + o + ' ' + b + '/' + d, h, s;
    if (o === '×') { n = a * b; k = c * d; h = 'On multiplie en haut et en bas : ' + a + ' × ' + b + ' = ' + n + ' et ' + c + ' × ' + d + ' = ' + k + '. '; }
    else if (o === '÷') { n = a * d; k = c * b; h = 'Diviser, c’est multiplier par l’inverse : ' + a + '/' + c + ' × ' + (b === 1 ? d : d + '/' + b) + '. '; }
    else { var A = a * m / c, B = b * m / d; n = o === '+' ? A + B : A - B; k = m; h = c === d ? 'Le bas reste ' + c + ' : ' + a + ' ' + o + ' ' + b + ' = ' + n + '. ' : 'Même bas : ' + (c === m ? '' : a + '/' + c + ' = ' + A + '/' + m) + (c === m || d === m ? '' : ' et ') + (d === m ? '' : b + '/' + d + ' = ' + B + '/' + m) + '. ' + A + ' ' + o + ' ' + B + ' = ' + n + '. '; }
    s = simple(n, k); return { texte: t, bon: n / k, rep: s, aide: h + 'Résultat : ' + n + '/' + k + (s !== n + '/' + k ? ' = ' + s : '') + '.' };
  }
  var BAS = ' ,,demi,tiers,quart,cinquième,sixième,septième,huitième,neuvième,dixième,onzième,douzième,treizième,quatorzième,quinzième,seizième,dix-septième,dix-huitième,dix-neuvième,vingtième'.split(',');
  // un texte de calcul en mots, pour la voix : « −3² » ne se lit pas tout seul
  function parler(t) {
    return String(t).replace(/(\d)\u202f(?=\d)/g, '$1').replace(/(\d+)\/(\d+)/g, function (m, n, d) { return +d > 1 && BAS[d] ? (n === '1' ? 'un' : n) + ' ' + BAS[d] + (+n > 1 && d !== '3' ? 's' : '') : n + ' sur ' + d; })
      .replace(/f(′?)\(([^)]*)\)/g, function (m, p, x) { return 'f' + (p ? ' prime' : '') + ' de ' + x; }).replace(/f′/g, 'f prime').replace(/\((−?[\d,]+)\)/g, '$1').replace(/(\d)\(/g, '$1 fois (')
      .replace(/[⁰¹²³⁴⁵⁶⁷⁸⁹⁻ⁿ]+/g, function (e) { return e === '²' ? ' au carré' : e === '³' ? ' au cube' : ' puissance ' + e.replace(/./g, function (c) { return c === '⁻' ? 'moins ' : c === 'ⁿ' ? 'n' : '⁰¹²³⁴⁵⁶⁷⁸⁹'.indexOf(c); }); })
      .replace(/\)\(/g, ') fois (').replace(/\(/g, ' entre parenthèses ').replace(/\)/g, ', ').replace(/4ac/g, '4 a c').replace(/(\d)x/g, '$1 x').replace(/\bax\b/g, 'a x').replace(/√\s*/g, ' la racine carrée de ').replace(/Δ/g, 'delta')
      .replace(/−/g, ' moins ').replace(/×/g, ' fois ').replace(/÷/g, ' divisé par ').replace(/\+/g, ' plus ').replace(/=/g, ' égale ').replace(/%/g, ' pour cent').replace(/€/g, 'euros').replace(/(\d) cm\b/g, '$1 centimètres').replace(/ ;/g, ',').replace(/…/g, 'et ainsi de suite')
      .replace(/ +/g, ' ').replace(/ ([,.])/g, '$1').replace(/,+ *([,.?])/g, '$1').trim().replace(/,$/, '');
  }

  /* ---------- la question : texte, réponse, explication ---------- */
  function fr(n) { n = net(n); var s = String(Math.abs(n)).split('.'); return (n < 0 ? '−' : '') + s[0].replace(/\B(?=(\d{3})+$)/g, '\u202f') + (s[1] ? ',' + s[1] : ''); }
  var ORAL = { '+': 'plus', '−': 'moins', '×': 'fois', '÷': 'divisé par' };
  function total(q) { var v = q.o === '+' ? q.a + q.b : q.o === '−' ? q.a - q.b : q.o === '×' ? q.a * q.b : q.a / q.b; return Math.round(v * 100) / 100; }
  function habiller(id, q) {
    var x = { savoir: id, a: q.a, o: q.o, b: q.b, points: 0, suite: '', unite: '', trou: false, touches: TOUCHES[id] || '' }, a = q.a, b = q.b, n = q.n;
    if (q.texte) { x.texte = q.texte; x.bon = q.bon; x.aide = q.aide; x.suite = q.suite || ''; x.unite = q.unite || ''; x.trou = !!q.trou; x.oral = q.oral || (q.suite ? parler(q.texte + '. ') + ' Combien vaut ' + parler(q.suite.replace(/ = $/, '')) + ' ?' : q.trou ? parler(q.texte.replace('?x', 'combien de x').replace('?', 'combien')) + ' ?' : 'Combien font ' + parler(q.texte) + ' ?'); x.rep = q.rep || fr(q.bon); return x; }
    if (q.q === 'compte') { x.compte = n; x.texte = 'Combien d’étoiles ?'; x.oral = 'Combien y a-t-il d’étoiles ?'; x.bon = n; x.aide = 'Il y en a ' + n + '.'; }
    else if (q.q === 'apres') { x.texte = fr(n) + ', puis ?'; x.oral = 'Quel nombre vient juste après ' + n + ' ?'; x.bon = n + 1; x.aide = 'Après ' + n + ', c’est ' + (n + 1) + '.'; }
    else if (q.q === 'trou') { x.texte = a + ' + ? = ' + b; x.oral = a + ' plus combien égale ' + b + ' ?'; x.bon = b - a; x.aide = b === 100 && a < 90 ? 'De ' + a + ' à ' + (Math.ceil(a / 10) * 10) + ' : ' + (Math.ceil(a / 10) * 10 - a) + '. Puis jusqu’à 100 : ' + (100 - Math.ceil(a / 10) * 10) + '. En tout ' + (b - a) + '.' : a + ' + ' + (b - a) + ' = ' + b + '.'; }
    else if (q.q === 'moitie') { x.texte = 'La moitié de ' + n; x.oral = 'Quelle est la moitié de ' + n + ' ?'; x.bon = n / 2; x.aide = n / 2 + ' + ' + n / 2 + ' = ' + n + '.'; }
    else if (q.q === 'part') { var nom = { '1/2': 'La moitié', '1/3': 'Le tiers', '1/4': 'Le quart', '3/4': 'Les trois quarts', '2/3': 'Les deux tiers', '1/5': 'Le cinquième' }[q.h + '/' + b]; x.texte = nom + ' de ' + n; x.oral = 'Combien font ' + nom.toLowerCase() + ' de ' + n + ' ?'; x.bon = n / b * q.h; x.aide = n + ' ÷ ' + b + ' = ' + n / b + (q.h > 1 ? ', puis ' + n / b + ' × ' + q.h + ' = ' + x.bon : '') + '.'; }
    else if (q.q === 'priorite') { x.texte = a + ' + ' + b + ' × ' + q.c; x.oral = a + ' plus ' + b + ' fois ' + q.c; x.bon = a + b * q.c; x.aide = 'La multiplication d’abord : ' + b + ' × ' + q.c + ' = ' + b * q.c + ', puis ' + a + ' + ' + b * q.c + ' = ' + x.bon + '.'; }
    else if (q.q === 'pourcent') { x.texte = q.p + ' % de ' + n; x.oral = 'Combien font ' + q.p + ' pour cent de ' + n + ' ?'; x.bon = n * q.p / 100; x.aide = { 10: '10 %, c’est diviser par 10', 20: '20 %, c’est diviser par 5', 25: '25 %, c’est le quart', 50: '50 %, c’est la moitié' }[q.p] + ' : ' + x.bon + '.'; }
    else { x.bon = total(q); x.texte = fr(a) + ' ' + q.o + ' ' + fr(b); x.oral = 'Combien font ' + fr(a) + ' ' + ORAL[q.o] + ' ' + fr(b) + ' ?'; x.aide = methode(q, x.bon); }
    x.rep = fr(x.bon); return x;
  }
  function methode(q, t) {
    var a = q.a, b = q.b, f = fr(a) + ' ' + q.o + ' ' + fr(b) + ' = ' + fr(t) + '.', ua = u(a), db = Math.floor(b / 10) * 10;
    if (a % 1 || b % 1) return 'En dixièmes : ' + Math.round(a * 10) + ' ' + q.o + ' ' + Math.round(b * 10) + ' = ' + Math.round(t * 10) + '. Donc ' + f;
    if (q.o === '+') {
      if (a === b && a <= 10) return 'C’est un double : ' + f;
      if (b < 10 && ua && ua + b > 10) return a + ' + ' + (10 - ua) + ' = ' + (a + 10 - ua) + ', il reste ' + (b - 10 + ua) + ' : ' + (a + 10 - ua) + ' + ' + (b - 10 + ua) + ' = ' + t + '.';
      if (b >= 100 && a >= 100) { var c = Math.floor(b / 100) * 100; return fr(a) + ' + ' + fr(c) + ' = ' + fr(a + c) + (b - c ? ', puis ' + fr(a + c) + ' + ' + (b - c) + ' = ' + fr(t) : '') + '.'; }
      if (b > 10 && u(b)) return a + ' + ' + db + ' = ' + (a + db) + ', puis ' + (a + db) + ' + ' + u(b) + ' = ' + t + '.';
    }
    if (q.o === '−') {
      if (t < 0) return 'On descend sous zéro : ' + a + ' − ' + a + ' = 0, il reste ' + (b - a) + ' à enlever. ' + f;
      if (b < 10 && ua && ua < b) return a + ' − ' + ua + ' = ' + (a - ua) + ', il reste ' + (b - ua) + ' à enlever : ' + t + '.';
      if (b >= 100) { var d = Math.floor(b / 100) * 100; return a + ' − ' + d + ' = ' + (a - d) + (b - d ? ', puis ' + (a - d) + ' − ' + (b - d) + ' = ' + t : '') + '.'; }
      if (b > 10 && u(b)) return a + ' − ' + db + ' = ' + (a - db) + ', puis ' + (a - db) + ' − ' + u(b) + ' = ' + t + '.';
    }
    if (q.o === '×') {
      if (a > 10 && b > 10 && b < 100 && u(b)) return a + ' × ' + db + ' = ' + a * db + ' et ' + a + ' × ' + u(b) + ' = ' + a * u(b) + '. En tout ' + fr(t) + '.';
      if (a > 10 && b < 10) return a - ua + ' × ' + b + ' = ' + (a - ua) * b + ' et ' + ua + ' × ' + b + ' = ' + ua * b + '. En tout ' + t + '.';
      if (b > 2 && b < 10 && a > 2 && a < 10) return a + ' × ' + (b - 1) + ' = ' + a * (b - 1) + ', et encore ' + a + ' : ' + t + '.';
    }
    if (q.o === '÷') return fr(b) + ' × ' + fr(t) + ' = ' + fr(a) + ', donc ' + f;
    return f;
  }
  // le savoir d'un calcul quelconque, pour les autres jeux
  function classer(a, o, b) {
    o = { '-': '−', '*': '×', x: '×', '/': '÷', ':': '÷' }[o] || o; var x = Math.max(a, b), n = Math.min(a, b), t = a + b;
    if (!isFinite(a) || !isFinite(b)) return '';
    if (a < 0 || b < 0) return a % 1 || b % 1 ? '' : o === '+' ? 'relplus' : o === '−' ? 'relmoins' : 'relfois';
    if (a % 1 || b % 1) { if (o === '×') return b === 10 || b === 100 ? 'foisdec' : 'foisdec2'; if (o === '÷') return b === 10 || b === 100 ? 'foisdec' : ''; }
    if (o === '+') { if (a % 1 || b % 1) return 'decimal'; if (x >= 1000) return 'plus4'; if (x > 99) return 'plus3'; if (t <= 5) return 'plus5'; if (t <= 10) return 'plus10'; if (a === b && x <= 10) return 'double'; if (x === 10) return 'dix'; if (x < 10) return 'passe'; if (!(u(a) || u(b))) return 'dizaines'; if (n < 10) return u(x) + n >= 10 ? 'plus1r' : x < 20 ? 'plus20' : 'plus1'; if (!u(n) || !u(x)) return 'plusdiz'; return u(a) + u(b) >= 10 ? 'plus2r' : 'plus2'; }
    if (o === '−') { if (a < b) return 'negatif'; if (a % 1 || b % 1) return 'decimalm'; if (a > 100) return 'moins3'; if (a <= 5) return 'moins5'; if (a <= 10) return 'moins10'; if (!u(a) && !u(b)) return 'moinsdiz'; if (a <= 20 && b < 10) return u(a) >= b ? 'moins20' : 'moinspasse'; if (b < 10) return u(a) >= b ? 'moins20' : 'moins1r'; return u(a) >= u(b) ? 'moins2' : 'moins2r'; }
    if (o === '×') { if (n === 10 || n === 100 || x === 100) return x > 10 ? 'foisdix' : 'fois510'; if (n > 10) return 'fois22'; if (x > 10) return 'fois21'; if (n <= 2) return 'fois2'; if (x === 10 || a === 5 || b === 5) return 'fois510'; return n <= 4 ? 'fois34' : 'fois69'; }
    if (o === '÷') { if (a / b > 10) return 'divise2'; return b === 2 || b === 5 || b === 10 ? 'partage' : 'divise'; }
    return '';
  }

  /* ---------- ce que sait un joueur ---------- */
  function lire(id) { var d = J.lire(CLE + id, {}); return { s: d.s && typeof d.s === 'object' ? d.s : {}, r: Array.isArray(d.r) ? d.r : [], e: d.e && typeof d.e === 'object' ? d.e : null, f: Math.max(0, Math.floor(+d.f) || 0) }; }
  // le niveau de l'enfant dans les jeux de calcul, qui a remplacé son âge le 24/12/2026 : l'âge ne donne que le point de départ (joueurs.js, « le niveau »)
  var DOMAINE = ['jeu-calcul', 'jeu-tables', 'jeu-3d-sentier', 'jeu-fractions', 'jeu-monnaie', 'jeu-mesures', 'jeu-train'];
  function niveau(j) { return j ? J.force(j, DOMAINE) : 7; }
  function depart(s, age) { return 0.95 / (1 + Math.exp(-2 * (age + 0.4 - s.age - 0.6))); }
  var JOUR = 864e5;
  function etat(d, s, age) {
    var x = d.s[s.id], m, h, jours; if (!Array.isArray(x)) { m = depart(s, age); return { m: m, h: m, j: 0, ok: 0, ko: 0 }; }
    m = Math.max(0, Math.min(1, +x[0] || 0)); h = Math.max(m, Math.min(1, +x[1] || 0)); jours = Math.max(0, Date.now() / JOUR - (+x[2] || 0));
    return { m: m, h: Math.max(0, h - Math.min(0.25, Math.max(0, jours - 21) * 0.008)), j: +x[2] || 0, ok: +x[3] || 0, ko: +x[4] || 0 };
  }
  function range(d, s, e) { d.s[s.id] = [+e.m.toFixed(3), +Math.max(e.h, e.m).toFixed(3), +(Date.now() / JOUR).toFixed(2), e.ok, e.ko]; }
  function gain(h) { return Math.round(5 * Math.pow(1 - h, 1.3)); }
  function perte(m, age) { var p = m >= 0.8 ? 3 : m >= 0.55 ? 2 : m >= 0.35 ? 1 : 0; return age < 6 ? Math.min(1, p) : p; }
  // l'élan : après six réponses justes d'affilée, un savoir jamais raté est su en deux réponses au lieu de cinq ou six. Celui qui sait déjà monte vite, à tout âge.
  var ELAN = 6;
  // juste ou non → { points, su } ; ms : le temps mis ; quoi : le texte du calcul, pour ne pas payer deux fois la même question d'affilée
  function noter(id, savoir, juste, ms, quoi) {
    var j = J.un(id), s = PAR[savoir]; if (!j || !s) return { points: 0, su: 0, neuf: false };
    var age = niveau(j), d = lire(id), e = etat(d, s, age), elan = d.f >= ELAN && !e.ko, redite = !!quoi && d.r.indexOf(quoi) >= 0, avant = e.m, p;
    if (juste) {
      p = redite ? 0 : gain(e.h);
      e.m += (1 - e.m) * (redite ? 0.06 : elan ? 0.55 : ms > (s.age > 11 ? 75000 : 25000) ? 0.13 : ms > 0 && ms < 5000 ? 0.3 : 0.22); e.ok++;
      s.avant.forEach(function (k) { var y = etat(d, PAR[k], age), m = y.m + (1 - y.m) * 0.15; if (m <= 0.93) { y.m = m; y.h = Math.max(y.h, m); range(d, PAR[k], y); } });
    } else {
      p = e.ok ? -perte(e.m, +j.age) : -Math.min(1, perte(e.m, +j.age));      // supposé su, jamais montré : un point au plus
       e.m *= 0.65; e.ko++;
      // la descente : raté deux fois et pas su ; les calculs d'avant, supposés sus d'après l'âge mais jamais posés, sont à vérifier d'abord
      if (e.ko >= 2 && e.m < 0.5) s.avant.forEach(function (k) { var y = etat(d, PAR[k], age); if (y.ok + y.ko || y.m <= 0.5) return; y.m = 0.5; y.h = Math.min(y.h, 0.65); range(d, PAR[k], y); });
    }
    d.f = juste ? Math.min(999, d.f + (redite ? 0 : 1)) : 0;
    range(d, s, e); if (J.actif() && J.actif().id === id && !/\/jeu-(calcul|tables)\//.test(monde.location ? monde.location.pathname : '')) J.resultat(juste);      // ces deux-là le disent eux-mêmes
    if (quoi) { d.r.push(quoi); d.r = d.r.slice(-30); }
    if (!d.e) d.e = { g: 0, p: 0, ok: 0, n: 0, m: '' };
    d.e.n++; if (juste) d.e.ok++; if (p > 0) d.e.g += p; else d.e.p -= p; d.e.m = (monde.document && document.title || 'Calcul').split(/ [—–|:-] /)[0].slice(0, 40);
    J.ecrire(CLE + id, d);
    return { points: p, su: e.m, neuf: juste && avant < 0.8 && e.m >= 0.8, savoir: s };
  }
  // la série entre dans le livre de comptes : une ligne pour les points gagnés, une pour les points perdus
  function solder(id) {
    var d = lire(id), e = d.e, r = { gagne: 0, perdu: 0, justes: 0, total: 0 }; if (!e) return r;
    d.e = null; if (!J.ecrire(CLE + id, d)) return r;
    var x = e.g > 0 && J.mouvement(id, e.g, 'jeu', e.m + ' : ' + e.ok + (e.ok > 1 ? ' justes' : ' juste') + ' sur ' + e.n), y = e.p > 0 && J.mouvement(id, -e.p, 'faute', e.m + ' : erreurs sur des calculs déjà sus');
    if (x && x.habit) J.annoncer(J.un(id), x.p, x.habit);                       // un nouvel habit : on le montre, porté
    return { gagne: x ? x.p : 0, perdu: y ? -y.p : 0, justes: e.ok, total: e.n };
  }

  /* ---------- la question suivante ----------
   * On reste deux ou trois questions sur le même savoir, puis on change. Une fois sur cinq, et plus souvent après trois erreurs d'affilée, on révise un calcul su. Le reste du temps, on
   * prend parmi les quatre premiers savoirs pas encore sus dont ceux d'avant tiennent bien : la difficulté monte toute seule avec l'enfant. */
  var cours = { id: '', s: '', n: 0, ok: 0 }, rates = 0;      // rates : erreurs d'affilée ; à partir de trois, plus souvent un calcul su, pour ne pas décourager
  function cle(q) { return q.texte + (q.compte || '') + (q.suite ? ' ' + q.suite : ''); }
  function suivante(id) {
    var j = J.un(id), age = niveau(j), d = lire(id), v = {}, l, s = null, q, k; SAVOIRS.forEach(function (x) { v[x.id] = etat(d, x, age); }); var sommet = SAVOIRS.reduce(function (m, x) { return v[x.id].ok > 1 && v[x.id].m >= 0.8 ? Math.max(m, x.age) : m; }, age);
    if (cours.id === id && cours.s && cours.n < 3 && cours.ok < 2 && v[cours.s].m < 0.85) s = PAR[cours.s];
    if (!s) {
      var sus = SAVOIRS.filter(function (x) { return v[x.id].m >= 0.8 && x.id !== cours.s && x.age > sommet - 3; }), neufs = SAVOIRS.filter(function (x) { return v[x.id].m < 0.8 && x.id !== cours.s && x.avant.every(function (a) { return v[a].m >= 0.55; }); });
      neufs.sort(function (a, b) { return a.age - b.age; });
      if (sus.length && (Math.random() < (rates > 2 ? 0.6 : 0.2) || !neufs.length)) { sus.sort(function (a, b) { return v[a.id].j - v[b.id].j; }); s = parmi(sus.slice(0, 4)); }
      else { l = neufs.slice(0, 4); s = l.length ? l[Math.floor(Math.pow(Math.random(), 1.4) * l.length)] : SAVOIRS.filter(function (x) { return x.age <= age + 1; }).pop(); }
      cours = { id: id, s: s.id, n: 0, ok: 0 };
    }
    for (k = 0; k < 40; k++) { q = habiller(s.id, s.tire()); if (d.r.indexOf(cle(q)) < 0) break; }
    q.cle = cle(q); q.gain = d.r.indexOf(q.cle) >= 0 ? 0 : gain(v[s.id].h); q.risque = (v[s.id].ok ? perte(v[s.id].m, +(j || {}).age || 7) : Math.min(1, perte(v[s.id].m, 7))); q.nom = s.nom; q.petit = s.age < 5; cours.n++;
    return q;
  }
  function repondre(id, q, juste, ms) { if (juste) { cours.ok++; rates = 0; } else { cours.ok = 0; rates++; } return noter(id, q.savoir, juste, ms, q.cle); }
  function bilan(id) { var j = J.un(id), d = lire(id), age = niveau(j); return SAVOIRS.map(function (s) { var e = etat(d, s, age); return { id: s.id, nom: s.nom, age: s.age, m: e.m, h: e.h, justes: e.ok, erreurs: e.ko, vu: !!d.s[s.id] && e.ok + e.ko > 0 }; }); }

  // Calcul.sait('fois69') : à quel point le joueur actif sait ce calcul (0 à 1, d'après son âge tant qu'il ne l'a pas posé) ; null sans joueur
  function sait(k) { var j = J && J.possible && J.actif(); return j && PAR[k] ? etat(lire(j.id), PAR[k], niveau(j)).m : null; }

  monde.Calcul = { SAVOIRS: SAVOIRS, suivante: suivante, repondre: repondre, solder: solder, bilan: bilan, classer: classer, noter: noter, gain: gain, perte: perte, fr: fr, parler: parler, habiller: habiller, sait: sait,
    // pour les autres jeux de calcul : Calcul.dit(8, '+', 5, juste, millisecondes) note la réponse du joueur actif ; les points entrent au livre en quittant la page
    dit: function (a, o, b, juste, ms) { var j = J && J.possible && J.actif(), k = classer(+a, o, +b); if (!j || !k) return null; var x = noter(j.id, k, !!juste, ms || 0, a + ' ' + o + ' ' + b); if (x.points) J.annoncer(j, x.points, 0); return x; } };
  if (J && J.possible) {
    J.liste().forEach(function (j) { solder(j.id); });                          // une série interrompue la dernière fois
    if (monde.addEventListener) monde.addEventListener('pagehide', function () { var j = J.actif(); if (j) solder(j.id); });
  }
})(window);
