/* Les exercices du CE1 : les nombres jusqu'à mille. Même forme que dans exos.js (k va de 0, la plus simple, à 4) ; les noms finissent par « M ».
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
})(typeof window === 'undefined' ? global : window);
