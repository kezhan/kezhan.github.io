/* Le calcul de chaque joueur : ce qu'il sait déjà, ce qu'il apprend, et ce que vaut une réponse.
 *   <script src="../joueurs/calcul.js"></script>  après joueurs.js
 *
 * Quarante-six savoirs, de « compter jusqu'à 5 » aux nombres négatifs. Pour chacun, m (0 à 1) dit à quel point il est su :
 *   au départ, m vient de l'âge ; une réponse juste le monte (plus si elle est rapide), une erreur le baisse ; réussir 45 + 56 fait aussi monter 6 + 5.
 * Une réponse juste rapporte de 0 à 5 points : 5 × (1 − h)^1,3, où h est le plus haut niveau déjà atteint. Un calcul maîtrisé ne rapporte donc plus rien,
 * et se tromper exprès pour regagner ne sert à rien. Après trois semaines sans y revenir, h baisse un peu : réviser rapporte de nouveau.
 * Une erreur ne coûte rien quand on apprend, 1 à 3 points quand le calcul était censé être su (1 au plus avant 6 ans).
 *
 * Gardé dans joueurs-savoirs-ID : { s: { savoir: [m, h, jour, justes, erreurs] }, r: dernières questions, e: série en cours }. */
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
    ['negatif', 'Les nombres négatifs', 12, 'moins2r priorite', function () { var a = r(2, 12); return op(a, '−', a + r(1, 12)); }]
  ].map(function (x) { return { id: x[0], nom: x[1], age: x[2], avant: x[3] ? x[3].split(' ') : [], tire: x[4] }; });
  var PAR = {}; SAVOIRS.forEach(function (s) { PAR[s.id] = s; });

  /* ---------- la question : texte, réponse, explication ---------- */
  function fr(n) { n = Math.round(n * 100) / 100; var s = String(Math.abs(n)).split('.'); return (n < 0 ? '−' : '') + s[0].replace(/\B(?=(\d{3})+$)/g, '\u202f') + (s[1] ? ',' + s[1] : ''); }
  var ORAL = { '+': 'plus', '−': 'moins', '×': 'fois', '÷': 'divisé par' };
  function total(q) { var v = q.o === '+' ? q.a + q.b : q.o === '−' ? q.a - q.b : q.o === '×' ? q.a * q.b : q.a / q.b; return Math.round(v * 100) / 100; }
  function habiller(id, q) {
    var x = { savoir: id, a: q.a, o: q.o, b: q.b, points: 0 }, a = q.a, b = q.b, n = q.n;
    if (q.q === 'compte') { x.compte = n; x.texte = 'Combien d’étoiles ?'; x.oral = 'Combien y a-t-il d’étoiles ?'; x.bon = n; x.aide = 'Il y en a ' + n + '.'; }
    else if (q.q === 'apres') { x.texte = fr(n) + ', puis ?'; x.oral = 'Quel nombre vient juste après ' + n + ' ?'; x.bon = n + 1; x.aide = 'Après ' + n + ', c’est ' + (n + 1) + '.'; }
    else if (q.q === 'trou') { x.texte = a + ' + ? = ' + b; x.oral = a + ' plus combien égale ' + b + ' ?'; x.bon = b - a; x.aide = b === 100 && a < 90 ? 'De ' + a + ' à ' + (Math.ceil(a / 10) * 10) + ' : ' + (Math.ceil(a / 10) * 10 - a) + '. Puis jusqu’à 100 : ' + (100 - Math.ceil(a / 10) * 10) + '. En tout ' + (b - a) + '.' : a + ' + ' + (b - a) + ' = ' + b + '.'; }
    else if (q.q === 'moitie') { x.texte = 'La moitié de ' + n; x.oral = 'Quelle est la moitié de ' + n + ' ?'; x.bon = n / 2; x.aide = n / 2 + ' + ' + n / 2 + ' = ' + n + '.'; }
    else if (q.q === 'part') { var nom = { '1/2': 'La moitié', '1/3': 'Le tiers', '1/4': 'Le quart', '3/4': 'Les trois quarts', '2/3': 'Les deux tiers', '1/5': 'Le cinquième' }[q.h + '/' + b]; x.texte = nom + ' de ' + n; x.oral = 'Combien font ' + nom.toLowerCase() + ' de ' + n + ' ?'; x.bon = n / b * q.h; x.aide = n + ' ÷ ' + b + ' = ' + n / b + (q.h > 1 ? ', puis ' + n / b + ' × ' + q.h + ' = ' + x.bon : '') + '.'; }
    else if (q.q === 'priorite') { x.texte = a + ' + ' + b + ' × ' + q.c; x.oral = a + ' plus ' + b + ' fois ' + q.c; x.bon = a + b * q.c; x.aide = 'La multiplication d’abord : ' + b + ' × ' + q.c + ' = ' + b * q.c + ', puis ' + a + ' + ' + b * q.c + ' = ' + x.bon + '.'; }
    else if (q.q === 'pourcent') { x.texte = q.p + ' % de ' + n; x.oral = 'Combien font ' + q.p + ' pour cent de ' + n + ' ?'; x.bon = n * q.p / 100; x.aide = { 10: '10 %, c’est diviser par 10', 20: '20 %, c’est diviser par 5', 25: '25 %, c’est le quart', 50: '50 %, c’est la moitié' }[q.p] + ' : ' + x.bon + '.'; }
    else { x.bon = total(q); x.texte = fr(a) + ' ' + q.o + ' ' + fr(b); x.oral = 'Combien font ' + fr(a) + ' ' + ORAL[q.o] + ' ' + fr(b) + ' ?'; x.aide = methode(q, x.bon); }
    return x;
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
    if (o === '+') { if (a % 1 || b % 1) return 'decimal'; if (x >= 1000) return 'plus4'; if (x > 99) return 'plus3'; if (t <= 5) return 'plus5'; if (t <= 10) return 'plus10'; if (a === b && x <= 10) return 'double'; if (x === 10) return 'dix'; if (x < 10) return 'passe'; if (!(u(a) || u(b))) return 'dizaines'; if (n < 10) return u(x) + n >= 10 ? 'plus1r' : x < 20 ? 'plus20' : 'plus1'; if (!u(n) || !u(x)) return 'plusdiz'; return u(a) + u(b) >= 10 ? 'plus2r' : 'plus2'; }
    if (o === '−') { if (a < b) return 'negatif'; if (a % 1 || b % 1) return 'decimalm'; if (a > 100) return 'moins3'; if (a <= 5) return 'moins5'; if (a <= 10) return 'moins10'; if (!u(a) && !u(b)) return 'moinsdiz'; if (a <= 20 && b < 10) return u(a) >= b ? 'moins20' : 'moinspasse'; if (b < 10) return u(a) >= b ? 'moins20' : 'moins1r'; return u(a) >= u(b) ? 'moins2' : 'moins2r'; }
    if (o === '×') { if (n === 10 || n === 100 || x === 100) return x > 10 ? 'foisdix' : 'fois510'; if (n > 10) return 'fois22'; if (x > 10) return 'fois21'; if (n <= 2) return 'fois2'; if (x === 10 || a === 5 || b === 5) return 'fois510'; return n <= 4 ? 'fois34' : 'fois69'; }
    if (o === '÷') { if (a / b > 10) return 'divise2'; return b === 2 || b === 5 || b === 10 ? 'partage' : 'divise'; }
    return '';
  }

  /* ---------- ce que sait un joueur ---------- */
  function lire(id) { var d = J.lire(CLE + id, {}); return { s: d.s && typeof d.s === 'object' ? d.s : {}, r: Array.isArray(d.r) ? d.r : [], e: d.e && typeof d.e === 'object' ? d.e : null }; }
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
  // juste ou non → { points, su } ; ms : le temps mis ; quoi : le texte du calcul, pour ne pas payer deux fois la même question d'affilée
  function noter(id, savoir, juste, ms, quoi) {
    var j = J.un(id), s = PAR[savoir]; if (!j || !s) return { points: 0, su: 0, neuf: false };
    var age = +j.age, d = lire(id), e = etat(d, s, age), redite = !!quoi && d.r.indexOf(quoi) >= 0, avant = e.m, p;
    if (juste) {
      p = redite ? 0 : gain(e.h);
      e.m += (1 - e.m) * (redite ? 0.06 : ms > 25000 ? 0.13 : ms > 0 && ms < 5000 ? 0.3 : 0.22); e.ok++;
      s.avant.forEach(function (k) { var y = etat(d, PAR[k], age), m = y.m + (1 - y.m) * 0.15; if (m <= 0.93) { y.m = m; y.h = Math.max(y.h, m); range(d, PAR[k], y); } });
    } else { p = -perte(e.m, age); e.m *= 0.65; e.ko++; }
    range(d, s, e);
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
    return { gagne: x ? x.p : 0, perdu: y ? -y.p : 0, justes: e.ok, total: e.n };
  }

  /* ---------- la question suivante ----------
   * On reste deux ou trois questions sur le même savoir, puis on change. Une fois sur cinq, on révise un calcul su. Le reste du temps, on
   * prend parmi les quatre premiers savoirs pas encore sus dont ceux d'avant tiennent bien : la difficulté monte toute seule avec l'enfant. */
  var cours = { id: '', s: '', n: 0, ok: 0 };
  function suivante(id) {
    var j = J.un(id), age = j ? +j.age : 7, d = lire(id), v = {}, l, s = null, q, k; SAVOIRS.forEach(function (x) { v[x.id] = etat(d, x, age); });
    if (cours.id === id && cours.s && cours.n < 3 && cours.ok < 2 && v[cours.s].m < 0.85) s = PAR[cours.s];
    if (!s) {
      var sus = SAVOIRS.filter(function (x) { return v[x.id].m >= 0.8 && x.id !== cours.s && x.age > age - 3; }), neufs = SAVOIRS.filter(function (x) { return v[x.id].m < 0.8 && x.id !== cours.s && x.avant.every(function (a) { return v[a].m >= 0.55; }); });
      neufs.sort(function (a, b) { return a.age - b.age; });
      if (sus.length && (Math.random() < 0.2 || !neufs.length)) { sus.sort(function (a, b) { return v[a.id].j - v[b.id].j; }); s = parmi(sus.slice(0, 4)); }
      else { l = neufs.slice(0, 4); s = l.length ? l[Math.floor(Math.pow(Math.random(), 1.4) * l.length)] : SAVOIRS.filter(function (x) { return x.age <= age + 1; }).pop(); }
      cours = { id: id, s: s.id, n: 0, ok: 0 };
    }
    for (k = 0; k < 40; k++) { q = habiller(s.id, s.tire()); if (d.r.indexOf(q.texte + (q.compte || '')) < 0) break; }
    q.cle = q.texte + (q.compte || ''); q.gain = d.r.indexOf(q.cle) >= 0 ? 0 : gain(v[s.id].h); q.risque = perte(v[s.id].m, age); q.nom = s.nom; q.petit = s.age < 5; cours.n++;
    return q;
  }
  function repondre(id, q, juste, ms) { if (juste) cours.ok++; else cours.ok = 0; return noter(id, q.savoir, juste, ms, q.cle); }
  function bilan(id) { var j = J.un(id), d = lire(id), age = j ? +j.age : 7; return SAVOIRS.map(function (s) { var e = etat(d, s, age); return { id: s.id, nom: s.nom, age: s.age, m: e.m, h: e.h, justes: e.ok, erreurs: e.ko, vu: !!d.s[s.id] && e.ok + e.ko > 0 }; }); }

  monde.Calcul = { SAVOIRS: SAVOIRS, suivante: suivante, repondre: repondre, solder: solder, bilan: bilan, classer: classer, noter: noter, gain: gain, perte: perte, fr: fr, habiller: habiller,
    // pour les autres jeux de calcul : Calcul.dit(8, '+', 5, juste, millisecondes) note la réponse du joueur actif ; les points entrent au livre en quittant la page
    dit: function (a, o, b, juste, ms) { var j = J && J.possible && J.actif(), k = classer(+a, o, +b); if (!j || !k) return null; var x = noter(j.id, k, !!juste, ms || 0, a + ' ' + o + ' ' + b); if (x.points) J.annoncer(j, x.points, 0); return x; } };
  if (J && J.possible) {
    J.liste().forEach(function (j) { solder(j.id); });                          // une série interrompue la dernière fois
    if (monde.addEventListener) monde.addEventListener('pagehide', function () { var j = J.actif(); if (j) solder(j.id); });
  }
})(window);
