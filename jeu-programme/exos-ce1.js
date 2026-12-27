/* Les exercices du CE1, dans l'ordre du programme. Même forme que dans exos.js (k va de 0, la plus simple, à 4) ; les noms finissent par « M ».
 * Type en plus : « construire » avec cent: true, où l'on pose aussi des plaques de cent. */
(function (monde) {
  'use strict';
  var O = monde.Exos, U = O.outils, X = O.X, N = '\u00a0', r = U.r, un = U.un, mel = U.mel, serie = U.serie, jusqua = U.jusqua, choix = U.choix, nombre = U.nombre, pl = U.pl, cap = U.cap, rect = U.rect, trait = U.trait, mot = U.mot, a = U.a, cible = U.cible, E = U.E, C = O.COULEURS, L = O.lettres, rang = O.rang;
  function plaque(x, y, T) { var s = rect(x, y, T, T, '#f6b7a6', '#a93622', 2), i; for (i = 1; i < 10; i++) s += '<path d="M' + (x + i * T / 10) + ' ' + y + 'v' + T + 'M' + x + ' ' + (y + i * T / 10) + 'h' + T + '" stroke="#c96a55" stroke-width=".8"/>'; return '<g class="plaque">' + s + '</g>'; }
  // c plaques de cent, d barres de dix, u cubes
  function cubes100(c, d, u) {
    var s = '', T = 58, i, x = 4, l; for (i = 0; i < c; i++) s += plaque(4 + (i % 3) * 64, 4 + Math.floor(i / 3) * 64, T); x = 4 + Math.min(c, 3) * 64 + (c ? 8 : 0); var lb = Math.max(1, d > 9 ? Math.ceil(d / 2) : d);
    for (i = 0; i < d; i++) s += '<g class="dix">' + serie(10, function (j) { return rect(x + (i % lb) * 14, 4 + Math.floor(i / lb) * 66 + j * 6, 10, 6, '#f7c552', '#a87512', 1); }).join('') + '</g>'; if (d) x += lb * 14 + 10; l = Math.ceil(u / 5);
    for (i = 0; i < u; i++) s += rect(x + (i % 5) * 16, 6 + Math.floor(i / 5) * 16, 11, 11, '#8fd0f0', '#1f6f9e', 1.5); return O.svg(Math.max(120, x + (u ? Math.min(5, u) * 16 : 0) + 4), Math.max(68, Math.ceil(c / 3) * 64 + 4, d > 9 ? 136 : 0, l * 16 + 8), s);
  }
  function cdu(n) { return [Math.floor(n / 100), Math.floor(n / 10) % 10, n % 10]; }
  function noms(c, d, u) { return [c ? pl(c, 'centaine') : '', d ? pl(d, 'dizaine') : '', u ? pl(u, 'unité') : ''].filter(Boolean); }
  function liste(t) { return t.length < 2 ? t.join('') : t.slice(0, -1).join(', ') + ' et ' + t[t.length - 1]; }
  function dire3(n) { var t = cdu(n); return liste(noms(t[0], t[1], t[2])); }
  function gros(t) { return '<p class="grand">' + t + '</p>'; }
  function pleins(m, M) { return jusqua(function () { return r(m, M); }, function (n) { var t = cdu(n); return t[0] !== t[1] && t[1] !== t[2] && t[0] !== t[2] && t[1] && t[2]; }); }

  X.compterM = function (k) {
    var c = r(1, k < 1 ? 3 : 6), d = r(1, 9), u = r(1, 9), n; if (k === 1) { if (r(0, 1)) d = 0; else u = 0; } if (k === 2) { c = r(1, 5); d = r(11, 18); u = r(0, 9); }
    if (k > 2) { c = r(2, 5); d = r(k > 3 ? 12 : 1, k > 3 ? 27 : 8); u = r(11, k > 3 ? 19 : 17); } n = c * 100 + d * 10 + u; var ex = liste([c * 100, d * 10, u].filter(Boolean).map(String)) + ', cela fait ' + n + '.';
    if (k > 2) return nombre(n, liste(mel(noms(c, d, u))) + ' : combien en tout ?', '', pl(c, 'centaine') + ', c’est ' + c * 100 + '. ' + pl(d, 'dizaine') + ', c’est ' + d * 10 + '. Avec ' + pl(u, 'unité') + ', cela fait ' + n + '.');
    return nombre(n, 'Combien de cubes ? Une plaque, c’est cent. Une barre, c’est dix.', cubes100(c, d, u), (d > 9 ? 'Dix barres font une plaque. ' : '') + ex);
  };
  X.construireM = function (k) {
    var n = k < 1 ? pleins(112, 398) : k === 2 ? r(1, 8) * 100 + un([r(1, 9), r(1, 9) * 10]) : pleins(k > 2 ? 210 : 123, 987), t = cdu(n), dit = 'Pose ' + (k === 1 ? L(n) : n) + ' cubes.';
    if (k === 3) dit = 'Pose ' + pl(t[0] * 10 + t[1], 'dizaine') + ' et ' + pl(t[2], 'unité') + '.'; if (k === 4) dit = 'J’ai besoin de ' + n + ' timbres : des plaques de cent, des carnets de dix, et des timbres seuls. Pose-les.';
    return { type: 'construire', cent: true, bon: n, dit: dit, aide: n + ', c’est ' + dire3(n) + '.' };
  };
  X.relationM = function (k) {
    var c = r(2, 9), d = r(1, 9), n = c * 100 + d * 10;
    if (k === 0) return r(0, 1) ? nombre(c * 10, 'Dans ' + c + ' centaines, combien de dizaines ?', cubes100(c, 0, 0), 'Une centaine, c’est dix dizaines. ' + c + ' centaines, c’est ' + c * 10 + ' dizaines.') : nombre(c * 100, 'Dans ' + c + ' centaines, combien d’unités ?', cubes100(c, 0, 0), 'Une centaine, c’est cent unités. ' + c + ' centaines, c’est ' + c * 100 + ' unités.');
    if (k === 1) return nombre(n, c * 10 + d + ' dizaines, cela fait combien d’unités ?', '', c * 10 + ' dizaines font ' + c * 100 + ', et ' + pl(d, 'dizaine') + (d > 1 ? ' font ' : ' fait ') + d * 10 + '. En tout : ' + n + '.');
    if (k === 2) return nombre(c * 10 + d, n + ' feutres, rangés par boîtes de dix. Combien de boîtes ?', gros(n), 'Dans ' + n + ', il y a ' + (c * 10 + d) + ' dizaines : on cache le dernier zéro.');
    var u = r(1, 9), m = n + u; if (k === 3) return nombre(c * 10 + d, 'Dans ' + m + ', combien de paquets de dix peut-on faire ?', gros(m), m + ', c’est ' + (c * 10 + d) + ' dizaines et ' + pl(u, 'unité') + '. On peut faire ' + (c * 10 + d) + ' paquets.');
    c = r(2, 4); d = r(2, 6); m = c * 100 + d * 10 + u; var f = function (x, y, z) { return liste([x ? pl(x, 'plaque') : '', y ? pl(y, 'carnet') : '', z ? pl(z, 'timbre') : ''].filter(Boolean)); };
    return choix(un([f(c - 1, d + 10, u), f(0, c * 10 + d, u), f(c, d - 1, u + 10)]), mel([f(c, d + 10, u), f(c, u === d ? d + 1 : u, d), f(c - 1, d + 1, u), f(c, d - 1, u)]).slice(0, 3), { dit: 'Il faut ' + m + ' timbres. Une plaque en a cent, un carnet en a dix. Quelle commande va ?', aide: 'Une plaque vaut dix carnets, et un carnet vaut dix timbres. On peut donc échanger, sans changer ' + m + '.' });
  };
  X.suiteM = function (k) {
    var p = [1, 10, 100, 1, 10][k], arriere = k === 4 || k === 3 && r(0, 1), n0 = k === 0 ? r(110, 880) : k === 1 ? r(12, 88) * 10 : k === 2 ? r(1, 5) * 100 + un([0, r(1, 9) * 10]) : k === 3 ? r(1, 9) * 100 - r(1, 3) : r(1, 8) * 100 + 50 + r(1, 39), t = serie(5, function (i) { return n0 + i * p; }), i = k > 2 ? r(1, 3) : r(1, 4); if (arriere) t.reverse();
    return nombre(t[i], 'Quel nombre manque dans la file ?', O.svg(400, 74, t.map(function (x, j) { return a(4 + j * 79, 6, rect(0, 0, 74, 60, j === i ? '#fff7d6' : '#e8f3fb', j === i ? C[3] : '#7fb0d0', 3, 12) + mot(37, 40, j === i ? '?' : x, 26)); }).join('')), 'On ' + (arriere ? 'recule' : 'avance') + ' de ' + p + ' à chaque fois. Il manque ' + t[i] + '.');
  };
  X.ecrituresM = function (k) {
    var n = pleins(k < 1 ? 121 : 213, k < 1 ? 498 : 987), t = cdu(n), c = t[0], d = t[1], u = t[2], x100 = c * 100 + u * 10 + d, x2 = d * 100 + c * 10 + u, x3 = n + (d < 9 ? 10 : -10), F = [function (z) { var y = cdu(z); return [y[0] * 100, y[1] * 10, y[2]].filter(Boolean).join(' + '); }, L, function (z) { return pl(Math.floor(z / 10), 'dizaine') + ' et ' + pl(z % 10, 'unité'); }, function (z) { var y = cdu(z); return '(' + y[0] + ' × 100) + (' + y[1] + ' × 10) + (' + y[2] + ' × 1)'; }];
    if (k === 1) return r(0, 1) ? nombre(n, 'Écris ce nombre en chiffres.', gros(L(n)), cap(L(n)) + ' s’écrit ' + n + '.') : choix(n, [x100, x2, x3], { dit: 'Quel nombre est écrit ? ' + cap(L(n)) + '.', vue: gros(L(n)), aide: cap(L(n)) + ' s’écrit ' + n + '.' });
    var f = F[k === 4 ? 3 : k === 3 ? 2 : k === 2 ? 1 : 0]; return choix(f(n), [x100, x2, x3].map(f), { dit: 'Quelle étiquette va avec ' + n + ' ?', vue: k ? gros(n) : cubes100(c, d, u), aide: n + ', c’est ' + dire3(n) + ' : ' + f(n) + '.' });
  };
  X.valeurM = function (k) {
    var n = pleins(213, 987), t = cdu(n), i = r(0, 2), P = [100, 10, 1], Q = ['centaines', 'dizaines', 'unités'], v = gros(n);
    if (k < 1) return nombre(t[i], 'Dans ' + n + ', quel est le chiffre des ' + Q[i] + ' ?', v, 'Dans ' + n + ', le ' + t[0] + ' compte les centaines, le ' + t[1] + ' les dizaines et le ' + t[2] + ' les unités.');
    if (k === 1) return nombre(t[i] * P[i], 'Dans ' + n + ', combien vaut le chiffre ' + t[i] + ' ?', v, 'Ici, le ' + t[i] + ' compte des ' + Q[i] + ' : il vaut ' + t[i] * P[i] + '.');
    if (k === 2) return nombre(n, 'Quel nombre a ' + liste([noms(0, 0, t[2])[0], noms(t[0], 0, 0)[0], noms(0, t[1], 0)[0]]) + ' ?', '', 'On écrit les centaines, puis les dizaines, puis les unités : ' + n + '.');
    if (k === 3) { var m = r(1, 9) * 100 + r(1, 9); return nombre(m, 'Quel nombre a ' + dire3(m) + ', et aucune dizaine ?', '', 'Il n’y a pas de dizaine : on écrit un zéro au milieu. C’est ' + m + '.'); }
    var s = t.slice().sort(function (x, y) { return y - x; }), g = r(0, 1); if (!g) s.reverse(); return nombre(+s.join(''), 'Avec les chiffres ' + liste(t.map(String)) + ', écris le plus ' + (g ? 'grand' : 'petit') + ' nombre possible.', gros(t.join(' ')), 'Le chiffre des centaines compte le plus : on y met le plus ' + (g ? 'grand' : 'petit') + '. C’est ' + s.join('') + '.');
  };
  X.comparerM = function (k) {
    var n = pleins(213, 879), t = cdu(n), y = k < 1 ? r(101, 999) : un([t[0] * 100 + t[2] * 10 + t[1], t[1] * 100 + t[0] * 10 + t[2], n]);
    if (k < 2) return choix(n < y ? '<' : n > y ? '>' : '=', ['<', '=', '>'], { dit: 'Quel signe va entre ' + n + ' et ' + y + ' ?', vue: gros(n + ' <i class="trou">?</i> ' + y), aide: n === y ? 'Les deux nombres sont égaux.' : 'Compare les centaines, puis les dizaines, puis les unités. ' + Math.max(n, y) + ' est plus grand que ' + Math.min(n, y) + '.' });
    if (k === 2) { var b = Math.floor(n / 100) * 100; return choix(b + ' et ' + (b + 100), [b - 100 + ' et ' + b, b + 100 + ' et ' + (b + 200)], { dit: 'Entre quelles centaines se trouve ' + n + ' ?', vue: gros(n), aide: n + ' est après ' + b + ' et avant ' + (b + 100) + '.' }); }
    if (k === 3) { n = r(2, 9) * 100 - r(0, 1); return choix(n - 1 + ' et ' + (n + 1), [n - 2 + ' et ' + n, n + ' et ' + (n + 2), n - 10 + ' et ' + (n + 10)], { dit: 'Quels nombres sont juste avant et juste après ' + n + ' ?', vue: gros(n), aide: 'Juste avant ' + n + ' : ' + (n - 1) + '. Juste après : ' + (n + 1) + '.' }); }
    b = n - n % 10; return choix(n, [b - r(1, 9), b + 10 + r(1, 9), n + 100], { dit: 'Quel nombre est compris entre ' + b + ' et ' + (b + 10) + ' ?', vue: gros(b + ' &lt; <i class="trou">?</i> &lt; ' + (b + 10)), aide: n + ' est supérieur à ' + b + ' et inférieur à ' + (b + 10) + '.' });
  };
  X.rangerM = function (k) {
    var n = [3, 4, 4, 5, 5][k], q = pleins(213, 879), c = cdu(q), t = k < 2 ? U.varies(n, 101, 999) : mel([q, c[0] * 100 + c[2] * 10 + c[1], c[0] * 100, c[1] * 100 + c[0] * 10 + c[2], c[2] * 100 + c[1] * 10 + c[0]]).slice(0, n), dec = k % 2 === 1, bon = t.map(function (x, i) { return i; }).sort(function (i, j) { return dec ? t[j] - t[i] : t[i] - t[j]; });
    return { type: 'ordre', items: t.map(function (x) { return { t: String(x) }; }), bon: bon, dit: dec ? 'Range du plus grand au plus petit : c’est l’ordre décroissant.' : 'Range du plus petit au plus grand : c’est l’ordre croissant.', aide: 'Compare d’abord les centaines, puis les dizaines. L’ordre est : ' + bon.map(function (i) { return t[i]; }).join(', ') + '.' };
  };
  // comprendre les mots : égal, supérieur, inférieur, compris entre
  X.motsM = function (k) {
    var n = r(2, 8) * 100 + r(11, 88), S = 'supérieur à ', I = 'inférieur à ', bas = [n - r(1, 9), n - 100], haut = [n + r(1, 9), n + 100];
    if (k < 2) { var s = r(0, 1); return choix(s ? un(haut) : un(bas), (s ? bas : haut).concat([n]), { dit: 'Touche le nombre ' + (s ? S : I) + n + '.', vue: gros(n), aide: cap(s ? 'supérieur' : 'inférieur') + ' veut dire plus ' + (s ? 'grand' : 'petit') + '. ' + n + ' n’est pas ' + (s ? S : I) + 'lui-même : il est égal.' }); }
    if (k === 2) { var m = un([haut[0], bas[0], n]), w = m > n ? S : m < n ? I : 'égal à '; return choix(w + n, [S + n, I + n, 'égal à ' + n], { dit: 'Le nombre ' + m + ' est…', vue: gros(m), aide: m + ' est ' + w + n + '.' }); }
    if (k === 3) { var g = n + r(8, 20), b = r(n + 1, g - 1); return choix(b, [n - r(1, 9), g + r(1, 9), g + 100], { dit: 'Quel nombre est compris entre ' + n + ' et ' + g + ' ?', aide: b + ' est supérieur à ' + n + ' et inférieur à ' + g + '.' }); }
    var x = r(2, 8) * 100, bon = x + r(1, 4) * 10 + r(1, 9); return choix(bon, [x - r(1, 40), x + 50 + r(1, 40), x + 100 + r(1, 40)], { dit: 'Je suis supérieur à ' + x + ' et inférieur à ' + (x + 50) + '. Qui suis-je ?', aide: 'Entre ' + x + ' et ' + (x + 50) + ', il n’y a que ' + bon + '.' });
  };
  X.droiteM = function (k) {
    var p = [10, 1, 100, 10, 1][k], o = k === 0 ? r(1, 8) * 100 : k === 1 ? r(11, 98) * 10 : k === 2 ? 0 : k === 3 ? r(11, 89) * 10 : r(111, 985), i = jusqua(function () { return r(2, 9); }, function (x) { return k > 2 || x !== 5; }), n = o + i * p, s = trait(12, 60, 392, 60, E, 4) + '<path d="M392 52l12 8-12 8z" fill="' + E + '"/>', lire = k === 4 || k === 2 && r(0, 1);
    for (var j = 0; j <= 10; j++) { var x = 20 + j * 36, ecrit = j === 0 || k > 2 && j === 1 || k < 3 && j === 10 || k < 2 && j === 5, d = trait(x, 46, x, 74, E, j % 5 ? 3 : 5) + (ecrit ? mot(x, 98 + (k > 2 && j === 1 ? 20 : 0), o + j * p, 18) : ''); s += lire ? d + (j === i ? '<path d="M' + x + ' 42l-9-15h18z" fill="' + C[0] + '"/>' : '') : cible(o + j * p, 'trait ' + j, x - 18, 14, 36, 106, d); }
    var aide = 'D’un trait au suivant, on avance de ' + p + '. On part de ' + o + ', ' + i + ' traits plus loin : ' + n + '.'; return lire ? nombre(n, 'Quel nombre montre la flèche rouge ?', O.svg(410, 124, s), aide) : { type: 'touche', bon: n, dit: 'Touche la place de ' + n + '.', vue: O.svg(410, 124, s), aide: aide };
  };
  // cent sièges numérotés par rang : dix par ligne
  function sieges(n, f) { return O.svg(392, Math.ceil(n / 10) * 38 + 4, serie(n, function (i) { var x = 6 + (i % 10) * 38, y = 2 + Math.floor(i / 10) * 38; return f(i + 1, x, y); }).join('')); }
  function siege(x, y, c) { return '<path d="M' + (x + 7) + ' ' + (y + 29) + 'v-17a11 9 0 0 1 22 0v17z" fill="' + c + '" stroke="' + E + '" stroke-width="2"/>' + rect(x + 3, y + 20, 30, 12, c, E, 2, 5); }
  X.ordinauxM = function (k) { var n = [30, 50, 70, 100, 100][k], b = r(Math.max(11, n - 48), n - 1); return { type: 'touche', bon: b, dit: 'Touche le ' + rang(b) + ' siège. Le premier est en haut à gauche.', vue: sieges(n, function (i, x, y) { return cible(i, 'siège', x, y, 36, 36, siege(x, y, i === 1 ? '#ffd35c' : Math.floor((i - 1) / 10) % 2 ? '#8fd0f0' : '#5aaee0')); }), aide: 'Il y a dix sièges par ligne. ' + (b > 9 ? pl(Math.floor(b / 10), 'ligne') + ' font ' + (b - b % 10) + (b % 10 ? ', et encore ' + b % 10 : '') + ' : voilà le ' + rang(b) + '.' : '') }; };
  X.rangM = function (k) {
    var b = r(k < 2 ? 12 : 41, k < 2 ? 48 : 97), n = k < 2 ? 50 : 100; if (k < 4) return nombre(b, 'À quelle place est le siège rouge ? Écris le nombre.', sieges(n, function (i, x, y) { return '<g' + (i === b ? ' class="rouge"' : '') + '>' + siege(x, y, i === b ? C[0] : i === 1 ? '#ffd35c' : '#cfe3f2') + '</g>'; }), 'Dix sièges par ligne : ' + pl(Math.floor((b - 1) / 10), 'ligne pleine', 'lignes pleines') + ', puis ' + ((b - 1) % 10 + 1) + '. C’est le ' + rang(b) + '.');
    var l = r(2, 8), m = r(2, 9); return nombre(l * 10 + m, 'Au cinéma, dix sièges par ligne. Je suis assis dans la ' + rang(l + 1, 1) + ' ligne, sur le ' + rang(m) + ' siège. En comptant depuis le tout premier siège, quelle est ma place ?', '', pl(l, 'ligne') + ' devant moi, c’est ' + l * 10 + ' sièges. Encore ' + m + ' : ma place est la ' + (l * 10 + m) + '.');
  };
  X.courseM = function (k) {
    var b = r(k < 2 ? 12 : 32, k < 2 ? 40 : 88), x = r(2, 5);
    if (k === 0) return choix(rang(b), [rang(b + 1), rang(b - 1), rang(b + 10)], { dit: 'Mon dossard dit ' + b + ' à l’arrivée. Je suis arrivé…', vue: gros(b), aide: b + ' : on dit ' + rang(b) + '.' });
    if (k === 1) return r(0, 1) ? nombre(b - 1, 'Je suis le ' + rang(b) + ' de la course. À quelle place est celui qui est juste devant moi ?', '', 'Juste devant le ' + rang(b) + ', il y a le ' + rang(b - 1) + '.') : nombre(b + 1, 'Je suis le ' + rang(b) + ' de la course. À quelle place est celui qui est juste derrière moi ?', '', 'Juste derrière le ' + rang(b) + ', il y a le ' + rang(b + 1) + '.');
    if (k === 2) return nombre(b - x, 'Je suis le ' + rang(b) + ' de la course. Je double ' + x + ' coureurs. À quelle place suis-je maintenant ?', '', 'Quand on double, on se rapproche de la première place : ' + b + ' − ' + x + ' = ' + (b - x) + '.');
    if (k === 3) return nombre(b + x, 'Je suis le ' + rang(b) + ' de la course. ' + cap(L(x)) + ' coureurs me doublent. À quelle place suis-je maintenant ?', '', x + ' personnes de plus sont devant moi : ' + b + ' + ' + x + ' = ' + (b + x) + '.');
    return nombre(x, 'Zoé est arrivée ' + rang(b, 1) + ' et Tom ' + rang(b + x + 1) + '. Combien de personnes sont arrivées entre les deux ?', '', 'On compte de ' + (b + 1) + ' à ' + (b + x) + ' : cela fait ' + x + ' personnes.');
  };
  X.devantM = function (k) {
    var n = k < 2 ? r(25, 60) : r(120, 190), b = r(k < 2 ? 11 : 31, k < 2 ? n - 5 : 99), q = k % 2; if (k === 4) return nombre(b + 1, b + ' cyclistes sont arrivés avant moi. À quelle place suis-je ? Écris le nombre.', '', b + ' sont passés, puis c’est moi : je suis à la place ' + (b + 1) + '.');
    return q ? nombre(n - b, n + ' cyclistes finissent la course. Combien arrivent après le ' + rang(b) + ' ?', '', 'Avec le ' + rang(b) + ', ' + b + ' cyclistes sont arrivés. Il en reste ' + n + ' − ' + b + ' = ' + (n - b) + '.') : nombre(b - 1, n + ' cyclistes finissent la course. Combien arrivent avant le ' + rang(b) + ' ?', '', 'Avant le ' + rang(b) + ', il y a les places 1 à ' + (b - 1) + ' : cela fait ' + (b - 1) + ' cyclistes.');
  };
  X.motifsM = function (k) {
    if (k > 2) { var o = r(1, 3), p = un([2, 5, 10]), b1 = r(11, 20), t; if (k === 3) return nombre(o + (b1 - 1) * p, 'Dans cette suite, quel est le ' + rang(b1) + ' nombre ?', gros(serie(5, function (i) { return o + i * p; }).join(', ') + '…'), 'Du premier au ' + rang(b1) + ', on avance ' + (b1 - 1) + ' fois de ' + p + '. On arrive à ' + (o + (b1 - 1) * p) + '.'); b1 = r(8, 11); t = r(0, 1); var v = serie(20, function (i) { return t ? Math.pow(2, i) : o + i * (i + 1) / 2; }); if (t) b1 = r(8, 10); return nombre(v[b1 - 1], 'Regarde comment la suite grandit. Quel est le ' + rang(b1) + ' nombre ?', gros(v.slice(0, 6).join(', ') + '…'), t ? 'Chaque nombre est le double de celui d’avant. Le ' + rang(b1) + ' est ' + v[b1 - 1] + '.' : 'On ajoute 1, puis 2, puis 3, puis 4… Le ' + rang(b1) + ' est ' + v[b1 - 1] + '.'); }
    var l = [2, 3, 4][k], m = mel('ABGFKR'.split('')).slice(0, l), b = r(k < 1 ? 31 : 41, 99), bon = m[(b - 1) % l], z = b - (b - 1) % l - 1;
    return choix(bon, m.filter(function (x) { return x !== bon; }), { dit: 'La suite se répète. Quelle est la ' + rang(b, 1) + ' lettre ?', vue: gros(serie(l * 2 + 1, function (i) { return m[i % l]; }).join(' ') + '…'), aide: 'Le motif a ' + l + ' lettres. Après ' + z + ' lettres, il recommence au début. Il reste ' + pl(b - z, 'lettre') + ' à compter.' });
  };
  O.cubes100 = cubes100;

  /* ===== les fractions ===== */
  var NOMS_D = { 2: 'demi', 3: 'tiers', 4: 'quart', 5: 'cinquième', 6: 'sixième', 8: 'huitième', 10: 'dixième', 7: 'septième', 9: 'neuvième', 12: 'douzième' };
  O.fraction = function (n, d) { var m = NOMS_D[d] || rang(d); return L(n) + ' ' + m + (n > 1 && d !== 3 ? 's' : ''); };
  function fr(n, d) { return n + '/' + d; }
  function pile(n, d) { return '<span class="frac"><b>' + n + '</b><b>' + d + '</b></span>'; }
  function frac(n, d) { return { v: pile(n, d), n: O.fraction(n, d) }; }
  // un tout partagé en d parts ; mis(i) : la part est coloriée ; vif : on peut toucher une part ; ecarts : des parts qui ne sont pas égales
  O.partage = function (forme, d, mis, vif, ecarts, c) {
    var s = '', i, x = 0; c = c || C[3];
    if (forme === 'disque') { for (i = 0; i < d; i++) { var g1 = 2 * Math.PI * i / d, g2 = 2 * Math.PI * (i + 1) / d, p = function (g) { return (80 + 72 * Math.sin(g)).toFixed(1) + ' ' + (80 - 72 * Math.cos(g)).toFixed(1); }; s += (d === 1 ? '<circle cx="80" cy="80" r="72"' : '<path d="M80 80L' + p(g1) + 'A72 72 0 ' + (d < 2 ? 1 : 0) + ' 1 ' + p(g2) + 'z"') + (vif ? ' data-k="p' + i + '"' : '') + ' class="part' + (mis(i) ? ' mise' : '') + '" fill="' + (mis(i) ? c : '#fff') + '" stroke="' + E + '" stroke-width="2.5"/>'; } return O.svg(160, 160, s); }
    for (i = 0; i < d; i++) { var w = ecarts ? ecarts[i] : 312 / d; s += '<rect x="' + (4 + x).toFixed(1) + '" y="4" width="' + w.toFixed(1) + '" height="64"' + (vif ? ' data-k="p' + i + '"' : '') + ' class="part' + (mis(i) ? ' mise' : '') + '" fill="' + (mis(i) ? c : '#fff') + '" stroke="' + E + '" stroke-width="2.5"/>'; x += w; } return O.svg(320, 72, s);
  };
  function dessinFrac(n, d, forme, c) { return O.partage(forme || un(['bande', 'disque']), d, function (i) { return i < n; }, false, null, c); }
  var UNIT = [2, 3, 4, 5, 6, 8, 10];
  function autres(d) { return mel(UNIT.filter(function (x) { return x !== d; })); }
  function parts(n) { return pl(n, 'part'); }

  X.fracUnM = function (k) {
    var d = un(k < 2 ? [2, 3, 4] : k < 3 ? [3, 4, 5, 6] : [5, 6, 8, 10]), a1 = autres(d), dire = O.fraction(1, d), sens = 'Le tout est partagé en ' + d + ' parts égales, et on en prend une : c’est ' + dire + ', ' + fr(1, d) + '.';
    if (k === 0) return choix(frac(1, d), [frac(1, a1[0]), frac(1, a1[1])], { dit: 'Quelle fraction est coloriée ?', vue: dessinFrac(1, d), aide: sens });
    if (k === 1 || k === 3) return { type: 'fraction', forme: k > 1 ? 'bande' : un(['bande', 'disque']), coupe: true, bon: [1, d], dit: 'Partage en parts égales, puis colorie ' + (k > 1 ? fr(1, d) : dire) + '.', aide: sens };
    if (k === 2) { var e = serie(d, function (i) { return i ? (312 - 312 / d / 2) / (d - 1) : 312 / d / 2; }), v = function (n, x, i) { return { v: O.partage('bande', x, function (j) { return j < n; }, false, i), n: i ? 'des parts qui ne sont pas égales' : O.fraction(n, x) }; }; return choix(v(1, d), [v(1, d, e), v(1, d + 1 > 6 ? d - 1 : d + 1), v(2, d)], { large: true, dit: 'Touche la bande où l’on a colorié ' + dire + '.', aide: 'Il faut ' + d + ' parts égales, et une seule coloriée. Si les parts ne sont pas égales, ce n’est pas ' + dire + '.' }); }
    var o = un(['de la tarte', 'du gâteau', 'du ruban', 'de la pizza']); return nombre(d, 'Mon morceau, c’est ' + dire + ' ' + o + '. Combien de morceaux pareils faut-il pour refaire le tout ?', '<p class="grand">' + pile(1, d) + '</p>', 'Dans le tout, il y a ' + d + ' fois ' + dire + '. Il faut ' + d + ' morceaux.');
  };
  X.fracM = function (k) {
    var d = un(k < 2 ? [3, 4, 5, 6] : [5, 6, 8, 10]), n = r(2, d - 1), a1 = autres(d), sens = parts(d) + ' égales en tout, ' + n + ' coloriées : ' + O.fraction(n, d) + ', ' + fr(n, d) + '.';
    if (k === 0) return choix(frac(n, d), [frac(d - n === n ? n - 1 : d - n, d), frac(n, a1[0] > n ? a1[0] : 10), frac(d, n)].filter(function (x) { return x.n !== O.fraction(n, d); }), { dit: 'Quelle fraction est coloriée ?', vue: dessinFrac(n, d), aide: sens });
    if (k === 1 || k === 2) return { type: 'fraction', forme: un(['bande', 'disque']), coupe: k > 1, bon: [n, d], dit: (k > 1 ? 'Partage en parts égales, puis colorie ' : 'Colorie ') + fr(n, d) + (k > 1 ? '.' : ' de la figure.'), aide: sens };
    if (k === 3) { var plein = r(0, 3) === 0; if (plein) return choix('le tout', ['la moitié', 'une seule part'], { dit: 'Je colorie ' + fr(d, d) + ' d’une bande. Qu’est-ce que j’ai colorié ?', vue: '<p class="grand">' + pile(d, d) + '</p>', aide: fr(d, d) + ', ce sont ' + d + ' parts sur ' + d + ' : c’est la bande entière, c’est 1.' }); return choix(frac(d - n, d), [frac(n, d), frac(d - n, a1[0]), frac(1, d)].filter(function (x) { return x.n !== O.fraction(d - n, d); }), { dit: 'Quelle fraction de la figure n’est pas coloriée ?', vue: dessinFrac(n, d), aide: d + ' parts en tout. ' + n + ' coloriées, il en reste ' + (d - n) + ' : ' + O.fraction(d - n, d) + '.' }); }
    var l = 340 / d, s = trait(28, 50, 368, 50, E, 4); d = un([3, 4, 5, 6]); n = r(1, d - 1); l = 340 / d; for (var i = 0; i <= d; i++) s += cible(i, 'trait ' + i, 28 + i * l - 27, 12, 54, 92, trait(28 + i * l, 36, 28 + i * l, 64, E, i % d ? 3 : 5) + (i % d ? '' : mot(28 + i * l, 90, i ? 1 : 0, 22)));
    return { type: 'touche', bon: n, dit: 'De 0 à 1, il y a ' + d + ' pas égaux. Touche la place de ' + fr(n, d) + '.', vue: O.svg(396, 112, s), aide: 'Un pas, c’est ' + O.fraction(1, d) + '. On part de 0 et on fait ' + n + ' pas.' };
  };
  X.motsFracM = function (k) {
    var d = un([3, 4, 5, 6, 8, 10]), n = jusqua(function () { return r(1, 9); }, function (x) { return x < d; }), den = k === 0, v = '<p class="grand">' + pile(n, d) + '</p>'; if (k < 2) return nombre(den ? d : n, 'Dans cette fraction, quel est le ' + (den ? 'dénominateur' : 'numérateur') + ' ?', v, 'Le numérateur est en haut : ' + n + '. Le dénominateur est en bas : ' + d + '.');
    if (k === 2) return r(0, 1) ? choix('en combien de parts égales on partage', ['combien de parts on prend', 'combien de personnes mangent'], { dit: 'Que dit le dénominateur ' + d + ' ?', vue: v, aide: 'Le dénominateur donne le nom des parts : ici, on partage en ' + d + '.' }) : choix('combien de parts on prend', ['en combien de parts égales on partage', 'combien coute le gâteau'], { dit: 'Que dit le numérateur ' + n + ' ?', vue: v, aide: 'Le numérateur compte les parts : ici, on en prend ' + n + '.' });
    if (k === 3) return choix(frac(n, d), [frac(d, n === 1 ? 2 : n), frac(n, un([12, 9, 7])), frac(n + 1, d)].filter(function (x) { return x.n !== O.fraction(n, d); }), { dit: 'Mon numérateur est ' + n + '. Mon dénominateur est ' + d + '. Quelle fraction suis-je ?', aide: 'Le numérateur en haut, le dénominateur en bas : ' + fr(n, d) + '.' });
    den = r(0, 1); return nombre(den ? d : n, 'Quel est le ' + (den ? 'dénominateur' : 'numérateur') + ' de la fraction coloriée ?', dessinFrac(n, d), 'Il y a ' + d + ' parts égales, c’est le dénominateur. ' + (n > 1 ? n + ' sont coloriées' : 'Une est coloriée') + ', c’est le numérateur.');
  };
  // deux fractions, l'une sous l'autre ; aligne : même bande, pour comparer d'un coup d'œil
  function deuxBandes(p, q) { return '<div class="duo">' + dessinFrac(p[0], p[1], 'bande', C[3]) + dessinFrac(q[0], q[1], 'bande', C[1]) + '</div>'; }
  function comparerFrac(k, tire, regle) {
    if (k === 3) { var t = tire(4), bon = t.map(function (x, i) { return i; }).sort(function (i, j) { return t[i][0] / t[i][1] - t[j][0] / t[j][1]; }); return { type: 'ordre', items: t.map(function (x) { return frac(x[0], x[1]); }), bon: bon, dit: 'Range ces fractions, de la plus petite à la plus grande.', aide: regle(t[bon[0]], t[bon[3]]) + ' L’ordre est : ' + bon.map(function (i) { return fr(t[i][0], t[i][1]); }).join(', ') + '.' }; }
    var p = tire(2), x = p[0][0] / p[0][1], y = p[1][0] / p[1][1], g = x > y ? p[0] : p[1], b = x > y ? p[1] : p[0];
    if (k === 4) { var q = un([['Léa', 'Tom'], ['Zoé', 'Sami'], ['Inès', 'Noé']]), ob = un([['pizzas', 'e pizza'], ['tartes', 'e tarte'], ['tablettes', 'e tablette']]); return choix(x > y ? q[0] : q[1], [x > y ? q[1] : q[0]], { dit: 'Il y a deux ' + ob[0] + ' de la même taille. ' + q[0] + ' mange ' + fr(p[0][0], p[0][1]) + ' d’un' + ob[1] + '. ' + q[1] + ' mange ' + fr(p[1][0], p[1][1]) + ' de l’autre. Qui mange le plus ?', aide: regle(b, g) }); }
    return choix(x > y ? '>' : '<', ['<', '=', '>'], { dit: 'Quel signe va entre ' + fr(p[0][0], p[0][1]) + ' et ' + fr(p[1][0], p[1][1]) + ' ?', vue: '<div class="empile"><p class="grand">' + pile(p[0][0], p[0][1]) + ' <i class="trou">?</i> ' + pile(p[1][0], p[1][1]) + '</p>' + (k < 2 ? deuxBandes(p[0], p[1]) : '') + '</div>', aide: regle(b, g) });
  }
  X.compFracM = function (k) { var d = un(k === 3 ? [6, 8, 10] : k < 1 ? [3, 4, 5] : [5, 6, 8, 10]); return comparerFrac(k, function (n) { return U.varies(n, 1, d).map(function (x) { return [x, d]; }); }, function (b, g) { return 'Toutes les parts ont la même taille. Celui qui en a le plus gagne : ' + fr(g[0], g[1]) + ' est plus grand que ' + fr(b[0], b[1]) + '.'; }); };
  X.compUnM = function (k) { return comparerFrac(k, function (n) { return mel(UNIT).slice(0, n).map(function (d) { return [1, d]; }); }, function (b, g) { return 'Plus on partage, plus les parts sont petites. En ' + b[1] + ', les parts sont plus petites qu’en ' + g[1] + ' : ' + fr(1, g[1]) + ' est plus grand que ' + fr(1, b[1]) + '.'; }); };
  X.addFracM = function (k) {
    var d = un(k < 2 ? [4, 5, 6] : [5, 6, 8, 10]), x = r(1, d - 2), y = r(1, d - x - (k === 3 ? 1 : 0)), m = k === 2, s = x + y, b = m ? y : s, P = m ? fr(s, d) + ' − ' + fr(x, d) : fr(x, d) + ' + ' + fr(y, d), aide = (m ? s + ' parts moins ' + parts(x) : parts(x) + ' et encore ' + parts(y)) + ' : cela fait ' + parts(b) + '. ' + P + ' = ' + fr(b, d) + '. Les parts gardent la même taille, le dénominateur ne change pas.', gr = '<p class="grand">' + (m ? pile(s, d) + ' − ' + pile(x, d) : pile(x, d) + ' + ' + pile(y, d)) + ' = <i class="trou">?</i></p>', faux = [frac(b, 2 * d > 12 ? 12 : 2 * d), frac(b < d ? b + 1 : b - 1, d), frac(m ? s : Math.max(x, y), d)].filter(function (z) { return z.n !== O.fraction(b, d); });
    if (k === 0) return choix(frac(s, d), faux, { dit: 'En orange, ' + fr(x, d) + '. En bleu, ' + fr(y, d) + '. Combien en tout ?', vue: O.partage('bande', d, function (i) { return i < x; }).replace(/fill="#fff"/g, (function () { var i = 0; return function () { return i++ < y ? 'fill="' + C[1] + '"' : 'fill="#fff"'; }; })()), aide: aide });
    if (k < 3) return { type: 'fraction', forme: 'bande', bon: [b, d], vue: gr, dit: 'Colorie le résultat de ' + P + '.', aide: aide };
    if (k === 3) return choix(frac(s, d), faux, { dit: un(['Lina mange #, et Hugo ', 'Maya mange #, et Aliou ', 'Alba mange #, et Léo ']).replace('#', fr(x, d) + ' d’une tablette') + fr(y, d) + '. Quelle fraction de la tablette est mangée en tout ?', vue: gr, aide: aide });
    x = r(1, d - 1); return choix(frac(d - x, d), [frac(x === d - x ? x + 1 : x, d), frac(d - x, d === 10 ? 5 : 10), frac(d, x === 1 ? 2 : x)].filter(function (z) { return z.n !== O.fraction(d - x, d); }), { dit: 'J’ai un gâteau entier. On en mange ' + fr(x, d) + '. Quelle fraction reste-t-il ?', vue: '<p class="grand">1 − ' + pile(x, d) + ' = <i class="trou">?</i></p>', aide: 'Un gâteau entier, c’est ' + fr(d, d) + '. ' + fr(d, d) + ' − ' + fr(x, d) + ' = ' + fr(d - x, d) + '.' });
  };

  /* ===== les quatre opérations ===== */
  O.rectangle = function (l, c, min) { var dx = Math.max(0, (min || 0) - c) * 13, dy = Math.max(0, (min || 0) - l) * 13; return O.svg(c * 26 + 8 + 2 * dx, l * 26 + 8 + 2 * dy, serie(l * c, function (i) { return '<circle class="point" cx="' + (dx + 17 + (i % c) * 26) + '" cy="' + (dy + 17 + Math.floor(i / c) * 26) + '" r="9" fill="' + C[Math.floor(i / c) % 2 ? 1 : 3] + '" stroke="' + E + '" stroke-width="2"/>'; }).join('')); };
  var NOM_CDU = ['centaines', 'dizaines', 'unités'];
  // une opération à poser : t les nombres, moins ou plus. La ligne ronde du haut sert aux retenues, si l'enfant en veut.
  function poser(t, moins) {
    var n = moins ? t[0] - t[1] : t.reduce(function (a, b) { return a + b; }), w = Math.max.apply(null, t.concat([n]).map(function (x) { return String(x).length; })), ch = function (x) { var s = String(x); return serie(w, function (i) { return s[i - w + s.length] || ''; }); }, l = [[''].concat(serie(w, function (i) { return i < w - 1 ? { r: 1, nom: 'retenue, colonne des ' + NOM_CDU[3 - w + i] } : ''; }))];
    t.forEach(function (x, i) { l.push([i ? (moins ? '−' : '+') : ''].concat(ch(x))); }); l.push([''].concat(ch(n).map(function (x, i) { return x === '' ? '' : { b: x, nom: 'chiffre des ' + NOM_CDU[3 - w + i] }; }))); return { lignes: l, n: n, w: w };
  }
  X.poseeM = function (k) {
    var moins = k === 2 || k === 3 || k === 4 && r(0, 1), ret = k !== 0 && k !== 2, col = function (x, i) { return Math.floor(x / Math.pow(10, i)) % 10; }, t = jusqua(function () { return moins ? [r(231, 989), r(112, 789)] : k === 4 ? [r(112, 480), r(34, 280), r(6, 98)] : [r(121, 780), r(k ? 45 : 112, 680)]; }, function (z) {
      var i, c = 0, m = 0; if (moins) { for (i = 0; i < 3; i++) if (col(z[0], i) < col(z[1], i)) c++; if (z[1] + 20 > z[0] || col(z[0], 0) < col(z[1], 0) && !col(z[0], 1)) return false; return ret ? c > 0 && (k < 4 || c > 1) : !c; }
      for (i = 0; i < 3; i++) { m = z.reduce(function (a, x) { return a + col(x, i); }, Math.floor(m / 10)); if (m > 9) c++; } return z.reduce(function (a, b) { return a + b; }) < 1000 && (ret ? c > 0 : !c); }), P = poser(t, moins), aide, u = t.map(function (x) { return x % 10; }), su = u.reduce(function (a, b) { return a + b; });
    if (!moins) aide = 'On commence par les unités : ' + u.join(' + ') + ' = ' + su + (su > 9 ? '. On écrit ' + su % 10 + ' et on retient ' + Math.floor(su / 10) + ' dans les dizaines' : '') + '. '; else aide = u[0] < u[1] ? 'Unités : ' + u[0] + ' − ' + u[1] + ', on ne peut pas. On casse une dizaine : ' + (u[0] + 10) + ' − ' + u[1] + ' = ' + (u[0] + 10 - u[1]) + '. ' : 'On commence par les unités : ' + u[0] + ' − ' + u[1] + ' = ' + (u[0] - u[1]) + '. ';
    return { type: 'cases', un: true, lignes: P.lignes, dit: 'Pose et calcule : ' + t.join(moins ? ' − ' : ' + ') + '.', piste: 'Commence par la colonne des unités, à droite.', aide: aide + t.join(moins ? ' − ' : ' + ') + ' = ' + P.n + '.' };
  };
  function assiettes(g, p) { return O.svg(Math.min(g, 5) * 66, Math.ceil(g / 5) * 66, serie(g, function (i) { return a((i % 5) * 66 + 3, Math.floor(i / 5) * 66 + 3, '<circle cx="30" cy="30" r="29" fill="#fff3dc" stroke="#d6a45c" stroke-width="2.5"/>' + serie(p, function (j) { return '<circle class="cerise" cx="' + (16 + (j % 3) * 14) + '" cy="' + (p > 3 ? p > 6 ? 16 + Math.floor(j / 3) * 14 : 23 + Math.floor(j / 3) * 15 : 30) + '" r="6" fill="' + C[0] + '" stroke="#8c2c1c" stroke-width="1.5"/>'; }).join('')); }).join('')); }
  X.foisM = function (k) {
    var x = r(2, k < 2 ? 5 : 6), y = jusqua(function () { return r(2, k < 2 ? 5 : 9); }, function (z) { return z !== x; }), P = x + ' × ' + y, add = serie(x, function () { return y; }).join(' + '), sens = P + ', c’est ' + x + ' fois ' + y + ' : ' + add + ' = ' + x * y + '.';
    if (k === 0) return choix(P, [x + ' + ' + y, x + ' × ' + (y + 1), y + ' × ' + (y === x + 1 ? y + 1 : x + 1)], { dit: 'Quelle multiplication va avec ces assiettes ?', vue: assiettes(x, y), aide: sens });
    if (k === 1) return { type: 'rangees', bon: [x, y], dit: 'Fabrique ' + P + ' : ' + x + ' rangées de ' + y + ' points.', aide: sens };
    if (k === 2) return nombre(x * y, 'Combien font ' + P + ' ?', O.rectangle(x, y), sens);
    if (k === 3) { var o = un(['×', '×', '+', '−']); if (o === '×' && x + y === x * y || x < 3) x = 3, y = y === 3 ? 4 : y; if (o === '−') x += 9; var v = o === '×' ? x * y : o === '+' ? x + y : x - y; return choix(o, ['+', '−', '×'], { dit: 'Quel signe manque ?', vue: gros(x + ' <i class="trou">?</i> ' + y + ' = ' + v), aide: x + ' ' + o + ' ' + y + ' = ' + v + '. Le signe × se lit « fois ».' }); }
    return choix(P, [add + ' + ' + y, x + ' + ' + y, y + ' × ' + y], { dit: 'Écris plus court : ' + add + '.', vue: gros(add), aide: 'On voit ' + x + ' fois le nombre ' + y + ' : ' + P + '.' });
  };
  X.commutM = function (k) {
    var x = r(2, 5), y = jusqua(function () { return r(3, 9); }, function (z) { return z > x; }), P = x + ' × ' + y, Q = y + ' × ' + x, sens = P + ' et ' + Q + ', c’est le même rectangle, vu dans un sens ou dans l’autre : ' + x * y + ' points.';
    if (k === 0) return nombre(x * y, P + ' = ' + x * y + '. Alors, combien font ' + Q + ' ?', '<div class="cote">' + O.rectangle(x, y) + O.rectangle(y, x) + '</div>', sens);
    if (k === 1) return choix(Q, [y + ' + ' + x, x + ' × ' + (y - 1), y + ' × ' + (x + 1)], { dit: 'Qu’est-ce qui fait autant que ' + P + ' ?', vue: gros(P + ' = <i class="trou">?</i>'), aide: sens });
    if (k === 2) return { type: 'rangees', bon: [y, x], dit: 'Voici ' + P + '. Tourne le rectangle : fabrique ' + Q + '.', vue: O.rectangle(x, y), aide: sens };
    if (k === 3) { var vrai = r(0, 1), f = y + ' × ' + x + ' = ' + x + ' × ' + (y - 1); return choix(vrai ? 'vrai' : 'faux', ['vrai', 'faux'], { dit: 'Cette égalité est-elle vraie ou fausse ?', vue: gros(vrai ? P + ' = ' + Q : f), aide: vrai ? sens : y + ' × ' + x + ' = ' + x * y + ', mais ' + x + ' × ' + (y - 1) + ' = ' + x * (y - 1) + '.' }); }
    y = r(6, 10); return nombre(2 * y, y + ' × 2, ce serait long à compter. Mais 2 × ' + y + ', c’est un double ! Combien cela fait-il ?', '', 'On a le droit de changer l’ordre : ' + y + ' × 2 = 2 × ' + y + ' = ' + 2 * y + '.');
  };

  /* ===== le calcul dans la tête ===== */
  var TROU = '<i class="trou">?</i>';
  function egalite(b, v, aide) { return nombre(b, 'Complète l’égalité.', gros(v), aide); }
  X.tablesM = function (k) { var x = r(k ? 4 : 2, 10), y = r(k ? 3 : 2, 9), s = x + y, f = k < 1 ? 0 : k === 1 ? r(1, 2) : k < 4 ? r(1, 4) : r(3, 4), v = [x + ' + ' + y + ' = ' + TROU, x + ' + ' + TROU + ' = ' + s, TROU + ' + ' + y + ' = ' + s, s + ' − ' + x + ' = ' + TROU, s + ' − ' + TROU + ' = ' + x][f]; return egalite([s, y, x, y, y][f], v, 'On retient : ' + x + ' + ' + y + ' = ' + s + '. Il fallait ' + [s, y, x, y, y][f] + '.'); };
  X.tablesxM = function (k) { var x = k < 1 ? un([2, 5, 10]) : k === 1 ? un([2, 3, 4, 5]) : un([3, 4, 5, 6, 10]), y = r(2, 9), p = x * y, f = k < 2 ? 0 : k === 2 ? 1 : k === 3 ? 2 : 3, prec = y > 2 ? x + ' × ' + (y - 1) + ' = ' + x * (y - 1) + ', et encore ' + x + ' : ' : ''; if (f === 3) return nombre(y, 'Dans ' + p + ', combien de fois ' + x + ' ?', gros(p), y + ' fois ' + x + ' font ' + p + '.'); return egalite([p, y, x][f], [x + ' × ' + y + ' = ' + TROU, x + ' × ' + TROU + ' = ' + p, TROU + ' × ' + y + ' = ' + p][f], prec + x + ' × ' + y + ' = ' + p + '.'); };
  X.usuelsM = function (k) {
    var x = k < 1 ? r(6, 15) : k === 1 ? r(4, 15) : un([20, 25, 30, 35, 40, 45, 50, 100, 150, 200, 250, 300, 500]), n; if (k > 2 && r(0, k > 3 ? 1 : 2)) { n = r(2, 4); if (k > 3) return nombre(n, 'Combien de pièces de 25 centimes faudrait-il pour faire ' + n * 25 + ' centimes ?', gros('25 × ' + TROU + ' = ' + n * 25), serie(n, function () { return 25; }).join(' + ') + ' = ' + n * 25 + '. Il en faut ' + n + '.'); return nombre(n * 25, 'Combien font ' + n + ' × 25 ?', gros(n + ' × 25'), 'On retient : 25, 50, 75, 100. ' + n + ' × 25 = ' + n * 25 + '.'); }
    return k === 1 || k > 1 && r(0, 1) ? nombre(x, 'Quelle est la moitié de ' + 2 * x + ' ?', gros(2 * x), 'La moitié de ' + 2 * x + ' est ' + x + ', car 2 × ' + x + ' = ' + 2 * x + '.') : nombre(2 * x, 'Quel est le double de ' + x + ' ?', gros(x), 'Le double de ' + x + ' : 2 × ' + x + ' = ' + 2 * x + '.');
  };
  function calcul(n, y, dit, aide) { return nombre(n + y, dit || 'Combien font ' + n + (y < 0 ? ' moins ' : ' plus ') + Math.abs(y) + ' ?', '<span class="calcul">' + [n, y < 0 ? '−' : '+', Math.abs(y)].join(N) + '</span>', aide); }
  function sauter(n, y, B, sol, piste, aide) { return { type: 'sauts', depart: n, boutons: B, bon: n + y, sol: sol, max: 5, piste: piste, dit: 'Pars de ' + n + '. En sautant, ' + (y < 0 ? 'enlève ' : 'ajoute ') + Math.abs(y) + '.', aide: aide }; }
  X.pmdizM = function (k) {
    var m = k % 2 === 1, u = k < 2 || k === 4 ? 10 : 100, c = r(2, 4), y = c * u * (m ? -1 : 1), n = jusqua(function () { return r(k < 2 ? 112 : 215, 890); }, function (x) { var z = Math.floor(x / 10) % 10; return x % 10 && x + y > 10 && x + y < 1000 && (u > 10 || (k < 4 ? m ? z >= c : z + c < 10 : z + c > 9)); }), q = pl(c, u > 10 ? 'centaine' : 'dizaine'), aide = Math.abs(y) + ', c’est ' + q + '. On les ' + (m ? 'enlève' : 'ajoute') + ', et ' + (u > 10 ? 'les dizaines et les unités' : 'les unités') + ' ne changent pas : ' + (n + y) + '.';
    return k === 1 || k === 2 ? sauter(n, y, [100, 10, -10, -100], serie(c, function () { return y / c; }), Math.abs(y) + ', c’est ' + q + '.', aide) : calcul(n, y, '', aide);
  };
  X.fois10M = function (k) {
    var n = k < 1 ? r(3, 9) : r(12, 99), aide = '10 × ' + n + ', c’est ' + n + ' dizaines : ' + n * 10 + '. Chaque chiffre avance d’une place et vaut dix fois plus.';
    if (k === 2) { var t = cdu(n * 10); return { type: 'cases', lignes: [['', 'centaines', 'dizaines', 'unités'], [String(n), '', String(Math.floor(n / 10)), String(n % 10)], ['10 × ' + n].concat(t.map(function (x, i) { return { b: x, nom: 'chiffre des ' + NOM_CDU[i] }; }))], un: true, tableau: true, piste: 'Les unités deviennent des dizaines, les dizaines deviennent des centaines.', dit: 'Multiplie ' + n + ' par 10 dans le tableau.', aide: aide }; }
    if (k === 3) return nombre(n, 'Quel nombre multiplié par 10 donne ' + n * 10 + ' ?', gros('10 × ' + TROU + ' = ' + n * 10), 'Dans ' + n * 10 + ', il y a ' + n + ' dizaines : 10 × ' + n + ' = ' + n * 10 + '.');
    return k === 4 ? nombre(n * 10, 'Il y a ' + n + ' boites de 10 craies. Combien de craies en tout ?', '', aide) : nombre(n * 10, 'Combien font 10 × ' + n + ' ?', gros('10 × ' + n), aide);
  };
  X.plus9M = function (k) { var y = k < 1 ? 9 : k < 3 ? 19 : 29, n = jusqua(function () { return r(k < 2 ? 23 : 124, k < 2 ? 78 : 890); }, function (x) { return x % 10 > 1; }), aide = 'On ajoute ' + (y + 1) + ', puis on enlève 1 : ' + n + ' + ' + (y + 1) + ' = ' + (n + y + 1) + ', et ' + (n + y + 1) + ' − 1 = ' + (n + y) + '.'; return k === 1 || k === 3 ? sauter(n, y, [10, -10, 1, -1], serie((y + 1) / 10, function () { return 10; }).concat([-1]), y + ', c’est ' + (y + 1) + ' moins 1.', aide) : calcul(n, y, '', aide); };
  X.moins9M = function (k) { var n = jusqua(function () { return r(k < 2 ? 21 : 124, k < 2 ? 98 : 990); }, function (x) { return x % 10 < 9; }), aide = 'On enlève 10, puis on rend 1 : ' + n + ' − 10 = ' + (n - 10) + ', et ' + (n - 10) + ' + 1 = ' + (n - 9) + '.'; return k === 1 || k === 2 ? sauter(n, -9, [10, -10, 1, -1], [-10, 1], '9, c’est 10 moins 1. Si on enlève 10, on a enlevé 1 de trop.', aide) : k === 4 ? nombre(n - 9, 'Il y avait ' + n + ' cerises dans le panier. Les oiseaux en ont mangé 9. Combien en reste-t-il ?', '', aide) : calcul(n, -9, '', aide); };
  X.moinspM = function (k) { var y = r(2, 8), n = jusqua(function () { return r(k < 2 ? 21 : 121, k < 2 ? 99 : 989); }, function (x) { return k < 1 ? x % 10 >= y : k === 3 ? x % 100 < y : x % 10 && x % 10 < y; }), u = n % 10, b = n - u; return calcul(n, -y, '', u >= y ? 'Seules les unités changent : ' + u + ' − ' + y + ' = ' + (u - y) + '. Il reste ' + (n - y) + '.' : (u ? 'On enlève d’abord ' + u + ' pour arriver à ' + b + ', puis encore ' + (y - u) : 'On part de ' + b + ' et on enlève ' + y) + ' : il reste ' + (n - y) + '.'); };
  X.moitieM = function (k) {
    var c = k < 2 ? 0 : k < 4 ? un([2, 4, 6, 8]) : un([3, 5, 7, 9]), d = k < 1 ? un([2, 4, 6, 8]) : k < 2 ? un([3, 5, 7, 9]) : k === 2 ? un([2, 4, 6, 8]) : r(1, 9), u = k < 3 ? r(1, 4) * 2 : k === 3 ? r(0, 4) * 2 : 0, n = c * 100 + d * 10 + u, h = n / 2, t = [c * 100, d * 10, u].filter(Boolean);
    if (k === 1 || k === 2) return { type: 'cases', lignes: [['le nombre'].concat(t.map(String)), ['sa moitié'].concat(t.map(function (x) { return { b: x / 2, nom: 'moitié de ' + x }; })), ['en tout', { b: h, nom: 'moitié de ' + n }]], dit: 'Coupe ' + n + ' en morceaux, et trouve la moitié de chacun. Puis ajoute.', aide: 'On ajoute les moitiés : ' + t.map(function (x) { return x / 2; }).join(' + ') + ' = ' + h + '. La moitié de ' + n + ' est ' + h + '.' };
    return nombre(h, 'Quelle est la moitié de ' + n + ' ?', gros(n), 'On coupe ' + n + ' : la moitié de ' + liste(t.map(function (x) { return x + ' est ' + x / 2; }).map(function (x, i) { return i ? 'celle de ' + x : x; })) + '. Cela fait ' + h + '.');
  };
  X.produitM = function (k) {
    var u = r(1, k < 2 ? 5 : 9), n = 10 + u, y = k < 2 ? r(2, 5) : r(3, 9), aide = n + ', c’est 10 + ' + u + '. ' + y + ' × 10 = ' + y * 10 + ' et ' + y + ' × ' + u + ' = ' + y * u + '. En tout : ' + y * n + '.', v = k === 1 || k > 2 ? '' : O.svg(n * 20 + 22, y * 20 + 8, serie(n * y, function (i) { var j = i % n; return '<circle class="point" cx="' + (12 + j * 20 + (j > 9 ? 10 : 0)) + '" cy="' + (14 + Math.floor(i / n) * 20) + '" r="7" fill="' + C[j > 9 ? 1 : 3] + '" stroke="' + E + '" stroke-width="1.5"/>'; }).join(''));
    if (k === 1 || k === 3) return { type: 'cases', lignes: [['×', '10', String(u)], [String(y), { b: y * 10, nom: y + ' fois 10' }, { b: y * u, nom: y + ' fois ' + u }], ['en tout', { b: y * n, nom: y + ' fois ' + n }]], piste: n + ', c’est 10 et ' + u + '.', dit: 'Calcule ' + y + ' × ' + n + '. On coupe ' + n + ' en 10 et ' + u + '.', aide: aide };
    return nombre(y * n, 'Combien font ' + y + ' × ' + n + ' ?', v || gros(y + ' × ' + n), aide);
  };

  /* ===== les problèmes ===== */
  // le schéma en barres : le tout au-dessus, les morceaux dessous ; un « ? » pour ce qu'on cherche
  function barres(tout, t) { var L = 320, S = t.reduce(function (s, x) { return s + x[0]; }, 0), x = 4, l = t.map(function (z) { return Math.max(74, L * z[0] / S); }), T = l.reduce(function (s, z) { return s + z; }, 0), s = rect(4, 4, L, 36, '#fff3c9', E, 2.5, 6) + mot(4 + L / 2, 30, tout, 22); t.forEach(function (z, i) { var w = l[i] * L / T; s += rect(x, 44, w, 36, ['#cfe6f8', '#d5efc8', '#f9d6cf'][i], E, 2.5, 6) + mot(x + w / 2, 70, z[1], 22); x += w; }); return O.svg(L + 8, 84, s); }
  function histoire(b, h, aide, v) { return nombre(b, h, v || '', aide); }
  X.pb1M = function (k) {
    var x = k < 1 ? r(24, 58) : r(125, 480), y = k < 1 ? r(12, 39) : r(38, 290), s = x + y, d = jusqua(function () { return r(k < 3 ? 8 : 25, 120); }, function (z) { return z !== x && x > z; }), c = r(0, 1), plus = x + ' + ' + y + ' = ' + s, moins = s + ' − ' + x + ' = ' + y;
    if (k < 2) return un([function () { return histoire(s, 'La bibliothèque a ' + x + ' romans et ' + y + ' livres sur les animaux. Combien de livres en tout ?', 'On cherche le tout : ' + plus + '.', barres('?', [[x, x], [y, y]])); }, function () { return histoire(y, 'Le bateau transporte ' + s + ' voyageurs. ' + x + ' sont des enfants. Combien d’adultes y a-t-il ?', 'On connait le tout et un morceau : ' + moins + '.', barres(s, [[x, x], [y, '?']])); }, function () { return histoire(y, 'J’ai ' + s + ' images. J’en ai déjà collé ' + x + '. Combien d’images dois-je encore coller ?', 'On enlève ce qui est collé : ' + moins + '.', barres(s, [[x, x], [y, '?']])); }])();
    if (k === 2) return c ? histoire(x + d, 'Léa a ' + x + ' points. Tom en a ' + d + ' de plus. Combien de points a Tom ?', 'Tom en a plus : ' + x + ' + ' + d + ' = ' + (x + d) + '.', barres('?', [[x, x], [d, d]])) : histoire(x - d, 'Léa a ' + x + ' points. Tom en a ' + d + ' de moins. Combien de points a Tom ?', 'Tom en a moins : ' + x + ' − ' + d + ' = ' + (x - d) + '.', barres(x, [[x - d, '?'], [d, d]]));
    if (k === 3) return c ? histoire(d, 'L’école du Port a ' + x + ' élèves. L’école du Parc en a ' + (x + d) + '. Combien d’élèves de plus y a-t-il au Parc ?', 'On cherche l’écart : ' + (x + d) + ' − ' + x + ' = ' + d + '.') : histoire(d, 'La girafe mesure ' + (x + d) + ' centimètres. Son petit mesure ' + x + ' centimètres. De combien de centimètres est-elle plus grande ?', 'On cherche l’écart : ' + (x + d) + ' − ' + x + ' = ' + d + '.');
    return c ? histoire(x - d, 'Inès a ' + x + ' perles. C’est ' + d + ' de plus que Hugo. Combien de perles a Hugo ?', 'Inès en a plus, donc Hugo en a moins : ' + x + ' − ' + d + ' = ' + (x - d) + '.') : histoire(x + d, 'Inès a ' + x + ' perles. C’est ' + d + ' de moins que Hugo. Combien de perles a Hugo ?', 'Inès en a moins, donc Hugo en a plus : ' + x + ' + ' + d + ' = ' + (x + d) + '.');
  };
  X.pb2M = function (k) {
    var x = r(k < 1 ? 45 : 130, k < 1 ? 98 : 340), y = r(12, k < 1 ? 28 : 65), z = jusqua(function () { return r(11, k < 1 ? 25 : 60); }, function (w) { return w !== y; }), un1, deux;
    if (k === 0) { un1 = x - y; return { type: 'cases', lignes: [['Après le premier arrêt', { b: un1, nom: 'après le premier arrêt' }], ['Après le deuxième arrêt', { b: un1 + z, nom: 'après le deuxième arrêt' }]], dit: 'Il y a ' + x + ' voyageurs dans le train. Au premier arrêt, ' + y + ' descendent. Au deuxième arrêt, ' + z + ' montent. Combien sont-ils à chaque fois ?', aide: x + ' − ' + y + ' = ' + un1 + ', puis ' + un1 + ' + ' + z + ' = ' + (un1 + z) + '.' }; }
    if (k === 1) return histoire(x - y - z, 'Dans la boite, il y a ' + x + ' perles : ' + y + ' rouges, ' + z + ' bleues, et le reste est vert. Combien de perles vertes ?', y + ' + ' + z + ' = ' + (y + z) + ', puis ' + x + ' − ' + (y + z) + ' = ' + (x - y - z) + '.', barres(x, [[y, y], [z, z], [x - y - z, '?']]));
    if (k === 2) { deux = y + z; return { type: 'cases', lignes: [['Le prix des deux', { b: deux, nom: 'le prix des deux' }], ['Ce qui reste', { b: x - deux, nom: 'ce qui reste' }]], dit: 'L’école a ' + x + ' euros. Elle achète un ballon à ' + y + ' euros et un filet à ' + z + ' euros. Combien d’euros lui reste-t-il ?', aide: y + ' + ' + z + ' = ' + deux + ', puis ' + x + ' − ' + deux + ' = ' + (x - deux) + '.' }; }
    if (k === 3) return histoire(2 * x + y, 'Le musée reçoit ' + x + ' visiteurs le matin, et ' + y + ' de plus l’après-midi. Combien de visiteurs dans la journée ?', 'L’après-midi : ' + x + ' + ' + y + ' = ' + (x + y) + '. Dans la journée : ' + x + ' + ' + (x + y) + ' = ' + (2 * x + y) + '.');
    return histoire(2 * x - y, 'Zoé a ' + x + ' cartes. Sami en a ' + y + ' de moins. Combien de cartes ont-ils à eux deux ?', 'Sami : ' + x + ' − ' + y + ' = ' + (x - y) + '. À eux deux : ' + x + ' + ' + (x - y) + ' = ' + (2 * x - y) + '.');
  };
  X.pb3M = function (k) {
    var g = r(3, 5), p = r(3, 6), n = g * p; if (k === 0) return histoire(n, 'Il y a ' + g + ' assiettes, avec ' + p + ' cerises dans chacune. Combien de cerises en tout ?', g + ' × ' + p + ' = ' + n + '.', assiettes(g, p));
    if (k === 1) return { type: 'partage', n: n, nb: g, taille: g, bon: p, dit: g + ' enfants se partagent ' + n + ' billes. Chacun en a autant. Distribue-les.', aide: 'À chaque tour, on donne ' + g + ' billes. Chacun en reçoit ' + p + ', car ' + g + ' × ' + p + ' = ' + n + '.' };
    if (k === 2) return { type: 'partage', n: n, groupes: true, taille: p, bon: g, dit: 'La fleuriste a ' + n + ' roses. Elle fait des bouquets de ' + p + ' roses. Fais les paquets.', aide: 'On fait des paquets de ' + p + ' jusqu’à la fin : il y en a ' + g + ', car ' + g + ' × ' + p + ' = ' + n + '.' };
    if (k === 3) { p = un([10, 20, 25, 50]); g = r(3, p === 25 ? 4 : 6); return histoire(g * p, 'Le gymnase a ' + g + ' rangées de ' + p + ' chaises. Combien de personnes peuvent s’asseoir ?', g + ' × ' + p + ' = ' + g * p + '.'); }
    p = r(4, 9); g = un([3, 4, 5, 6, 10]); return r(0, 1) ? histoire(p, 'On range ' + g * p + ' œufs dans des boites de ' + g + '. Combien de boites faut-il ?', 'Dans ' + g * p + ', il y a ' + p + ' fois ' + g + ' : ' + p + ' × ' + g + ' = ' + g * p + '. Il faut ' + p + ' boites.') : histoire(p, 'Le jardinier plante ' + g * p + ' tulipes en ' + g + ' rangées pareilles. Combien de tulipes dans chaque rangée ?', g + ' × ' + p + ' = ' + g * p + '. Il y a ' + p + ' tulipes par rangée.');
  };
})(typeof window === 'undefined' ? global : window);
