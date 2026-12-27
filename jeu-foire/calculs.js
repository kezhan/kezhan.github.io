/* La foire aux mille lancers : tous les calculs et tous les tirages, sans aucun dessin. verifier.js les refait dans node, avec une graine.
 * Règle d'or : un tirage est un vrai tirage (P.source, Math.random dans le jeu). Rien n'est retiré, rejoué ou arrangé pour faire joli. */
(function (R) {
  'use strict';
  var P = { source: Math.random };
  P.alea = function (g) { var a = ((g >>> 0) + 0x9e3779b9) | 0; return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  var u = function () { return P.source(); };
  P.entier = function (n) { return Math.floor(u() * n); };                       // de 0 à n − 1
  P.oui = function (p) { return u() < p; };
  P.des = function () { return 1 + P.entier(6); };
  P.fois = function (n, f) { var l = [], i; for (i = 0; i < n; i++) l.push(f(i)); return l; };
  P.melange = function (l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = P.entier(i + 1), x = l[i]; l[i] = l[j]; l[j] = x; } return l; };
  P.poignee = function (l, k) { l = l.slice(); for (var i = 0; i < k; i++) { var j = i + P.entier(l.length - i), x = l[i]; l[i] = l[j]; l[j] = x; } return l.slice(0, k); };      // sans remise
  P.cloche = function (m, s) { return m + s * Math.sqrt(-2 * Math.log(1 - u())) * Math.cos(2 * Math.PI * u()); };

  /* ---------- résumer ---------- */
  P.somme = function (l) { return l.reduce(function (a, b) { return a + b; }, 0); };
  P.moyenne = function (l) { return P.somme(l) / l.length; };
  P.mediane = function (l) { var t = l.slice().sort(function (a, b) { return a - b; }), n = t.length; return n % 2 ? t[(n - 1) / 2] : (t[n / 2 - 1] + t[n / 2]) / 2; };
  P.variance = function (l) { var m = P.moyenne(l); return P.moyenne(l.map(function (x) { return (x - m) * (x - m); })); };      // on a toute la classe : on divise par n
  P.ecart = function (l) { return Math.sqrt(P.variance(l)); };
  P.compte = function (l, v) { var k = 0; for (var i = 0; i < l.length; i++) if (l[i] === v) k++; return k; };
  P.paquets = function (l, debut, large, nb) { var t = P.fois(nb, function () { return 0; }); l.forEach(function (x) { var i = Math.floor((x - debut) / large); if (i >= 0 && i < nb) t[i]++; }); return t; };

  /* ---------- les lois ---------- */
  P.choix = function (n, k) { var r = 1, i; if (k < 0 || k > n) return 0; for (i = 1; i <= k; i++) r = r * (n - k + i) / i; return Math.round(r); };
  P.binomiale = function (n, p) { var t = [Math.pow(1 - p, n)], k; for (k = 1; k <= n; k++) t.push(t[k - 1] * (n - k + 1) / k * p / (1 - p)); return t; };      // t[k] : la chance d'avoir k succès sur n
  P.sommeDes = function (n) { var t = [1], i; for (i = 0; i < n; i++) { var s = P.fois(t.length + 6, function () { return 0; }); t.forEach(function (x, k) { for (var f = 1; f <= 6; f++) s[k + f] += x / 6; }); t = s; } return t; };      // t[s] : la chance que n dés fassent s
  P.bille = function (n) { return P.fois(n, function () { return P.oui(0.5) ? 1 : 0; }); };                                       // le chemin d'une bille : gauche ou droite, à chaque clou
  P.apres = function (serie) { var suite = [], k = 0; while (k < serie) { var x = P.oui(0.5) ? 1 : 0; suite.push(x); k = x ? k + 1 : 0; } suite.push(P.oui(0.5) ? 1 : 0); return suite; };      // on lance jusqu'à « serie » piles d'affilée, puis une fois encore

  /* ---------- estimer, tester ---------- */
  P.fourchette = function (k, n) { var f = k / n, d = 1 / Math.sqrt(n); return [Math.max(0, f - d), Math.min(1, f + d)]; };      // celle du lycée : au moins 95 fois sur 100 environ, dès 25 tirages, si la part est entre 20 et 80 sur cent
  P.zone = function (n) { var t = P.binomiale(n, 0.5), k = Math.floor(n / 2), bord = 0; for (var i = 0; i < k; i++) { bord += t[i]; if (2 * bord > 0.05) return [i, n - i]; } return [k, n - k]; };      // où tombent au moins 95 pièces honnêtes sur 100
  P.dehors = function (n) { var z = P.zone(n); return P.somme(P.binomiale(n, 0.5).filter(function (_, k) { return k < z[0] || k > z[1]; })); };

  /* ---------- apprendre ---------- */
  P.droite = function (l) { var mx = P.moyenne(l.map(function (q) { return q[0]; })), my = P.moyenne(l.map(function (q) { return q[1]; })), a = 0, b = 0; l.forEach(function (q) { a += (q[0] - mx) * (q[1] - my); b += (q[0] - mx) * (q[0] - mx); }); return { a: a / b, m: mx, b: my }; };      // y = b + a (x − m)
  P.lien = function (l) { var d = P.droite(l), s = 0, t = 0; l.forEach(function (q) { s += Math.pow(q[0] - d.m, 2); t += Math.pow(q[1] - d.b, 2); }); return d.a * Math.sqrt(s / t); };
  P.erreur = function (l, f) { return Math.sqrt(P.moyenne(l.map(function (q) { var e = q[1] - f(q[0]); return e * e; }))); };
  P.pas = function (l, d, vite) { var ga = 0, gb = 0, v = 0; l.forEach(function (q) { var x = q[0] - d.m, e = d.b + d.a * x - q[1]; ga += e * x; gb += e; v += x * x; }); return { m: d.m, a: d.a - vite * ga / v, b: d.b - vite * gb / l.length }; };      // la machine : un petit pas dans le sens où l'erreur baisse
  // la courbe de degré g qui passe le plus près des points (moindres carrés, base orthogonale : pas d'arrondi qui explose)
  P.courbe = function (l, g) {
    var a = Math.min.apply(null, l.map(function (q) { return q[0]; })), b = Math.max.apply(null, l.map(function (q) { return q[0]; })), z = function (x) { return (2 * x - a - b) / (b - a); }, xs = l.map(function (q) { return z(q[0]); }), base = [], k;
    function val(i, x) { var p = 1, q = 0, r, j; for (j = 0; j < i; j++) { r = (x - base[j].u) * p - (j ? base[j].v : 0) * q; q = p; p = r; } return p; }
    for (k = 0; k <= g; k++) { base.push({ u: 0, v: 0 }); var pk = xs.map(function (x) { return val(k, x); }), nk = P.somme(pk.map(function (p) { return p * p; })); base[k].n = nk; base[k].v = k ? nk / base[k - 1].n : 0; base[k].u = P.somme(pk.map(function (p, i) { return p * p * xs[i]; })) / nk; base[k].c = P.somme(pk.map(function (p, i) { return p * l[i][1]; })) / nk; }
    return function (x) { x = z(x); return P.somme(base.map(function (o, i) { return o.c * val(i, x); })); };
  };

  /* ---------- les données inventées ---------- */
  P.CLASSE = [117, 118, 120, 122, 125, 126, 127, 130, 132, 134, 135];             // moyenne 126, médiane 126, écart type 6, tout juste
  P.SERREE = [123, 124, 124, 125, 126, 126, 126, 127, 128, 128, 129];             // même moyenne, même médiane, écart type 1,8
  P.PIEDS = [[116, 18], [119, 17.6], [121, 18.9], [124, 18.6], [126, 19.4], [129, 19], [131, 20.2], [134, 19.9], [137, 21]];      // taille et longueur du pied, en centimètres
  P.LANCERS = [[1, 3.6], [3, 4.7], [5, 8.6], [7, 8.1], [9, 8], [11, 8.3], [13, 10.5]];      // pas d'élan, distance du lancer en mètres
  P.NOUVEAUX = [[2, 4.6], [4, 6.3], [6, 7.8], [8, 8.2], [10, 9.6], [12, 9.6]];
  P.ecole = function () { return P.fois(1000, function () { return Math.round(P.cloche(126, 6)); }); };
  P.foule = function () { return P.fois(300, function (i) { var b = i < 90; return { b: b, t: Math.round(P.cloche(b ? 135 : 122, 4)) }; }); };      // 90 grands près du panier de basket, 210 ailleurs
  P.jour = function (o) { var c = 14 + 20 * u(), g = Math.max(0, Math.round(3 * (c - 10) + P.cloche(0, 7))); return { c: c, g: o === 'ferme' ? 0 : o === 'offert' ? g + 60 : g, s: Math.max(0, Math.round(0.8 * (c - 10) + P.cloche(0, 2))) }; };      // la chaleur fait les deux ; les glaces ne font rien aux coups de soleil
  R.Calculs = P; if (typeof module !== 'undefined') module.exports = P;
})(typeof window !== 'undefined' ? window : globalThis);
