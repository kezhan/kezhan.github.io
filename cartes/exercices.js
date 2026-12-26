// Des questions neuves à chaque essai pour les étapes d'un savoir : Exercices[case]() rend [question, bonne, fausse, fausse]. Les nombres sont tirés, le résultat calculé.
(function (monde) {
  'use strict';
  function h(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
  function un(t) { return t[h(0, t.length - 1)]; }
  function n(x) { return String(Math.round(x * 1000) / 1000).replace('.', ',').replace('-', '−'); }
  function p(x) { return x < 0 ? '(' + n(x) + ')' : n(x); }
  function v(a, b) { return '(' + n(a) + ' ; ' + n(b) + ')'; }
  function q(t, bonne) { var f = []; Array.prototype.slice.call(arguments, 2).forEach(function (x) { x = String(x); if (x !== String(bonne) && f.indexOf(x) < 0) f.push(x); }); return [t, String(bonne), f[0], f[1]]; }
  function nq(t, r, a, b, c, d) { return q.apply(null, [t, n(r)].concat([a, b, c, d].filter(function (x) { return x !== undefined; }).map(n))); }
  function pgcd(a, b) { return b ? pgcd(b, a % b) : a; }
  function fr(a, b) { var g = pgcd(a, b); return a / g + (b / g === 1 ? '' : '/' + b / g); }
  var X = {
    reunir: function () { var a = h(2, 5), b = h(1, 4), c = un(['coccinelles', 'billes', 'pommes', 'canards']); return nq(a + ' ' + c + ' et encore ' + b + ' ' + c + '. Combien en tout ?', a + b, a + b + 1, a + b - 1); },
    echange: function () { var a = h(1, 5) * 10 + h(5, 9), b = h(1, 3) * 10 + h(5, 9); return nq(a + ' + ' + b + ' = ?', a + b, a + b - 10, a + b + 1, a + b + 10); },
    ordre: function () { var a = h(1, 9), b = h(11, 28), c = 10 - a; return nq('Change l’ordre pour aller vite : ' + a + ' + ' + b + ' + ' + c, a + b + c, a + b + c + 10, a + b + c - 1); },
    decimaux: function () { var a = h(3, 9), b = h(11 - a, 9); return nq('0,' + a + ' + 0,' + b + ' = ?', (a + b) / 10, (a + b) / 100, (a + b + 1) / 10, (a + b) / 10 + 1); },
    fractions: function () { var k = un([[2, 4], [3, 6], [2, 6], [5, 10], [4, 8], [2, 3], [3, 4]]), d = k[0] * k[1] / pgcd(k[0], k[1]), s = d / k[0] + d / k[1]; return q('1/' + k[0] + ' + 1/' + k[1] + ' = ?', fr(s, d), '2/' + (k[0] + k[1]), fr(1, d), fr(s + 1, d)); },
    relatifs: function () { var a = h(-8, 9), b = -h(3, 12); return nq(n(a) + ' + (' + n(b) + ') = ?', a + b, a - b, -a + b, a + b + 1, a + b - 2); },
    lettres: function () { var a = h(2, 6), b = h(2, 6), c = h(1, 5); return q('Écris plus court : ' + a + 'a + ' + b + 'b + ' + c + 'a', (a + c) + 'a + ' + b + 'b', (a + b + c) + 'ab', a + 'a + ' + (b + c) + 'b'); },
    vecteurs: function () { var a = h(-4, 5), b = h(-4, 5), c = h(1, 5), d = h(1, 5); return q('u = ' + v(a, b) + ' et v = ' + v(c, d) + '. Combien fait u + v ?', v(a + c, b + d), v(a - c, b - d), v(a + d, b + c), v(a + c, b - d)); },
    fonctions: function () { var x = h(1, 5), a = h(2, 4), b = h(1, 6); return nq('f(x) = ' + a + 'x et g(x) = x + ' + b + '. Combien fait (f + g)(' + x + ') ?', a * x + x + b, a * x * (x + b), a * x + b, a * x + x + b + 1); },
    matrices: function () { var a = h(1, 9), b = h(1, 9); return nq('Dans A, la case en haut à gauche vaut ' + a + '. Dans B, elle vaut ' + b + '. Et dans A + B ?', a + b, a * b, a + b + 1, a); },
    groupe: function () { var a = h(6, 11), b = h(12 - a + 1, 11); return nq('Il est ' + a + ' heures. Dans ' + b + ' heures, que montre l’aiguille ?', a + b - 12, a + b, a + b - 11, a + b - 10); },
    anneau: function () { var a = h(2, 9), b = h(2, 9), c = h(2, 9); return q(a + ' × (' + b + ' + ' + c + '), c’est aussi…', a + ' × ' + b + ' + ' + a + ' × ' + c, a + ' × ' + b + ' + ' + c, a + ' + ' + b + ' × ' + c); },
    espace: function () { var a = h(2, 4), b = h(2, 4); return q('u = (1 ; 0) et v = (0 ; 1). Combien fait ' + a + 'u + ' + b + 'v ?', v(a, b), v(b, a + 1), v(a + b, a + b), v(a + 1, b)); },
    partager: function () { var k = h(2, 4), m = h(2, 5); return nq(k * m + ' fraises pour ' + k + ' enfants. Combien chacun ?', m, m + 1, m - 1); },
    paquets: function () { var k = h(3, 5), m = h(2, 6); return nq(Array(k).fill(m).join(' + ') + ' = ' + k + ' × ' + m + ' = ?', k * m, k + m, k * m + m, k * m - 1); },
    paniers: function () { var k = h(3, 6), m = h(7, 9); return q(k + ' paniers, et ' + m + ' pommes dans chaque panier. Combien de pommes ?', k * m, k + m, k * m + k, k * (m - 1)); },
    tourner: function () { var a = h(3, 9), b = h(3, 9); return nq('Tu sais que ' + a + ' × ' + b + ' = ' + a * b + '. Alors ' + b + ' × ' + a + ' = ?', a * b, a * b + a, a + b, a * b - b); },
    distribuer: function () { var a = h(3, 9), b = h(12, 18); return nq(a + ' × ' + b + ' = ' + a + ' × 10 + ' + a + ' × ' + (b - 10) + ' = ?', a * b, a * b + 10, a * 10 + b - 10, a * b - a); },
    proportion: function () { var a = h(2, 4), b = h(3, 9), k = h(3, 5); return nq(a + ' cahiers coûtent ' + b + ' €. Combien coûtent ' + a * k + ' cahiers ?', b * k, b + a * k - a, b * k + b, b * k - 1); },
    aire: function () { var a = h(2, 9), b = h(2, 9); return nq('0,' + a + ' × 0,' + b + ' = ?', a * b / 100, a * b / 10, a * b, (a + b) / 10); },
    signes: function () { var a = -h(2, 9), b = -h(2, 9); return un([nq(p(a) + ' × ' + p(b) + ' = ?', a * b, -a * b, a + b, a * b + 1), nq(p(a) + ' × ' + -b + ' = ?', a * -b, a * b, a - b, a * -b - 1)]); },
    etirer: function () { var k = un([-3, -2, 2, 3]), a = h(-3, 4), b = h(1, 4); return q('u = ' + v(a, b) + '. Combien fait ' + n(k) + 'u ?', v(k * a, k * b), v(k + a, k + b), v(k * a, b), v(a, k * b), v(-k * a, k * b)); },
    scalaire: function () { var a = h(1, 4), b = h(1, 4), c = h(-3, 4), d = h(1, 4); return nq('u = ' + v(a, b) + ' et v = ' + v(c, d) + '. Combien fait u · v ?', a * c + b * d, a * c - b * d, (a + c) * (b + d), a * c + b * d + 1); },
    complexes: function () { var k = h(1, 7), r = ['1', 'i', '−1', '−i'][k % 4]; return q('i × i = −1. Tourne ' + k + ' fois d’un quart de tour à partir de 1 : où es-tu ?', r, ['i', '−1', '−i', '1'][k % 4], ['−1', '−i', '1', 'i'][k % 4]); },
    levier: function () { var m = un([[6, 1, 2], [6, 1, 3], [8, 1, 2], [8, 1, 4], [10, 1, 2], [9, 1, 3], [12, 1, 4], [12, 1, 3]]), r = m[0] * m[1] / m[2]; return nq(m[0] + ' kg à ' + m[1] + ' m de l’appui. À quelle distance mettre ' + m[2] + ' kg pour équilibrer ? (en mètres)', r, r + 1, r - 1, m[2]); },
    vitesse: function () { var s = h(2, 6), k = h(2, 9); return nq('En ' + s + ' secondes, elle fait ' + s * k + ' m. Combien de mètres par seconde ?', k, k + 1, s * k - s, s + k + 1); },
    fleches: function () { var a = h(4, 9) * 10, b = h(1, 3) * 10; return un([q('À gauche on tire avec ' + a + ' N, à droite avec ' + b + ' N. Où part la corde ?', 'À gauche', 'À droite', 'Nulle part'), nq('Deux forces dans le même sens : ' + a + ' N et ' + b + ' N. En tout, combien de newtons ?', a + b, a - b, a, a + b + 10)]); },
    poids: function () { var m = h(2, 9); return nq('Prends g = 10. Combien pèse un sac de ' + m + ' kg, en newtons ?', m * 10, m, m + 10, m * 100); },
    newton: function () { var m = h(2, 6), a = h(2, 8); return nq('F = m × a. Pour donner une accélération de ' + a + ' m/s² à ' + m + ' kg, combien de newtons ?', m * a, m + a, m * a + m, m * a - 1); },
    gravitation: function () { var k = h(2, 5); return q('La distance est multipliée par ' + k + '. La force est divisée par…', k * k, k, k * 2 === k * k ? 8 : k * 2, k * k * k); }
  };
  monde.Exercices = X;
})(typeof window === 'object' ? window : global);
