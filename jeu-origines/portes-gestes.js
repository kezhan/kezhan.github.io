/* Les gestes des quatre portes, les mêmes pour toutes les histoires, dans la forme des machines de gestes.js : retourner les étiquettes (le mot), remettre trois moments dans l'ordre (l'histoire), poser l'objet sur la ligne du temps (le moment), tirer le rideau (l'effet), et reculer d'un pas quand tout est ouvert. Rien ne s'y rate : une erreur explique, et l'on continue. */
(function (racine) {
  'use strict';
  var N = typeof require === 'function' && typeof module !== 'undefined', D = racine.Dessins || require('../jeu-musee/dessins.js'), X = racine.Objets || require('./objets.js'), P = racine.Portes || (N && require('./portes.js')), I = racine.PortesImages || (N && require('./portes-images.js')), A = (racine.Gestes || require('./gestes.js')).aides;
  var K = '#2b2340', r = D.r, c = D.c, p = D.p, en = D.en, t = X.M.t, Z = A.Z, dire = A.dire, saute = A.saute, G = {};
  function lignes(m, max) { var l = ['']; m.split(' ').forEach(function (w) { var d = l[l.length - 1]; if (d && (d + ' ' + w).length > max && !/^[?!:»;]/.test(w)) l.push(w); else l[l.length - 1] = d ? d + ' ' + w : w; }); return l; }
  function maj(m) { return m.charAt(0).toUpperCase() + m.slice(1); }

  G.mot = function (id) {
    var q = P.P[id].mot, k = q.pieces.length, vu = [], h = k > 2 ? 82 : 88, y0 = k > 2 ? 54 : 148;
    function y(i) { return y0 + i * (h + 12); }
    return A.jeu({ dit: (k > 2 ? 'Trois' : 'Deux') + ' étiquettes, l’une après l’autre. Touche-les pour les retourner !',
      svg: function () {
        var s = D.fond('pmo', ['#fbeaf4', '#e6bcd6']); if (k < 3) s += c(180, 52, 44, 'rgba(255,255,255,.6)') + en(180, 52, 0.84, X.un(id));
        return s + q.pieces.map(function (e, i) {
          var o = vu.indexOf(i) >= 0, m = '« ' + e[1] + ' »', w = o ? r(20, y(i) - h / 2, 320, h, 14, '#ffe27a', '#b0508f', 4) + t(180, y(i) - 14, 21, e[0], '#8a3a6c') + t(180, y(i) + 19, m.length > 20 ? 25 : 31, m, K) : r(20, y(i) - h / 2, 320, h, 14, '#fffaf0', '#b0508f', 4) + p('M306 ' + (y(i) - 9) + 'a11 11 0 1 0 6 12m2 -14v10h-10', '', '#b0508f', 4) + t(165, y(i) + 4, e[0].length > 12 ? 30 : 38, e[0], K) + t(165, y(i) + 32, 17, e[2], '#7a5a6e');
          return (i ? p('M180 ' + (y(i) - h / 2 - 12) + 'v12', '', '#b0508f', 6) : '') + (o && vu[vu.length - 1] === i ? saute(w) : w);
        }).join('');
      },
      zones: function () { return q.pieces.map(function (e, i) { return vu.indexOf(i) < 0 ? Z(i, 'retourner ' + e[0], 180, y(i), 324, h) : null; }).filter(Boolean); },
      touche: function (i) { i = +i; if (!q.pieces[i] || vu.indexOf(i) >= 0) return null; vu.push(i); var e = q.pieces[i], b = maj(e[0]) + ' : ' + e[1] + '.'; if (vu.length === k) { this.fini = true; return dire(b, 'juste'); } return dire(b + ' Et ' + (k - vu.length > 1 ? 'les autres' : 'l’autre') + ' ?', 'papier'); },
      suite: function () { return q.pieces.map(function (e, i) { return i; }).filter(function (i) { return vu.indexOf(i) < 0; }).map(String)[0]; } });
  };

  G.histoire = function (id, o) {
    var q = P.P[id].histoire, l = D.melange([0, 1, 2], o.alea), n = 0; if (l[0] === 0 && l[1] === 1) l = [1, 2, 0];
    return A.jeu({ dit: 'Trois moments mélangés ! Remets-les dans l’ordre. Qu’est-ce qui vient d’abord ?', lire: l.map(function (i) { return q.ordre[i]; }).join('. ') + '.',
      svg: function () {
        var s = D.fond('phi', ['#fdeed8', '#ecc393']) + p('M40 20V286', '', '#b8642a', 7, 'stroke-dasharray="1 14"');
        return s + l.map(function (i, j) { var y = 54 + j * 96, f = i < n, L = lignes(q.ordre[i], 24), w = r(12, y - 42, 336, 84, 16, f ? '#ffe27a' : '#fffaf0', '#b8642a', 4) + c(46, y, 23, f ? '#b8642a' : '#fff', '#b8642a', 4) + t(46, y + 11, 31, f ? i + 1 : '?', f ? '#fff' : '#b8642a') + L.map(function (m, a) { return t(208, y + 8 + (a - (L.length - 1) / 2) * 25, 21.5, m, K); }).join(''); return f && i === n - 1 ? saute(w) : w; }).join('');
      },
      zones: function () { return l.map(function (i, j) { return i < n ? null : Z(i, q.ordre[i], 180, 54 + j * 96, 340, 88); }).filter(Boolean); },
      touche: function (i) { i = +i; if (!(i >= n && i < 3)) return null; if (i > n) return dire('« ' + q.ordre[i] + ' » : cela vient plus tard. Avant, il a fallu autre chose.', 'non'); n++; if (n === 3) { this.fini = true; return dire('Un, deux, trois : dans l’ordre !', 'juste'); } return dire(q.ordre[i] + '. ' + (n === 1 ? 'Et ensuite ?' : 'Et pour finir ?'), 'papier'); },
      suite: function () { return String(n); } });
  };

  var NOMS = ['le temps des pyramides', 'le temps de Rome', 'le temps des châteaux', 'le temps des caravelles', 'le temps des premiers trains', 'le temps des fusées'], XS = [34, 92, 150, 208, 266, 324];
  G.moment = function (id) {
    var q = P.P[id].moment, vrai = I.x(q.an), cible = Math.round((vrai - 10) / 3.4), v = cible > 50 ? 12 : 88, essais = 0;
    function x() { return 10 + v * 3.4; }
    function ou() { return NOMS[XS.map(function (a, i) { return [Math.abs(a - x()), i]; }).sort(function (a, b) { return a[0] - b[0]; })[0][1]]; }
    return A.jeu({ dit: q.q,
      svg: function () { return I.ligne(id, x(), this.fini ? vrai : undefined, this.fini ? q.dit : ''); },
      curseur: function () { return { min: 0, max: 100, v: v, nom: 'Voyager dans le temps', dit: 'Près : ' + ou() }; },
      regle: function (y, l) { v = A.borne(Math.round(y), 0, 100); if (!l) return null; var e = x() - vrai; essais++; if (Math.abs(e) <= 17 || essais > 3) { this.fini = true; return dire(Math.abs(e) <= 17 ? 'Oui, c’est là : ' + q.dit + ' !' : 'C’était ici : ' + q.dit + '.', 'juste'); } return dire(maj(ou()) + ' ? ' + (e < 0 ? 'C’est venu ' + (e < -70 ? 'bien ' : 'un peu ') + 'plus tard. Va vers la fusée.' : 'C’est arrivé ' + (e > 70 ? 'bien ' : 'un peu ') + 'avant. Va vers les pyramides.')); },
      suite: function () { return { v: cible }; } });
  };

  G.effet = function (id) {
    var q = P.P[id].effet, v = 0;
    return A.jeu({ dit: 'Voici l’avant. Tire le rideau pour découvrir l’après !',
      svg: function () { return I.rideau(id, v, q.avant, q.apres); },
      curseur: function () { return { min: 0, max: 100, v: v, nom: 'Tirer le rideau', dit: v < 50 ? 'Avant : ' + q.avant : 'Après : ' + q.apres, inverse: true }; },
      regle: function (y, l) { v = A.borne(Math.round(y), 0, 100); if (!l) return null; if (v < 90) return dire('On voit déjà les deux. Tire jusqu’au bout !'); v = 100; this.fini = true; return dire('Avant : ' + q.avant + '. Après : ' + q.apres + '.', 'juste'); },
      suite: function () { return { v: 100 }; } });
  };

  G.recul = function (id) {
    var q = P.P[id], v = 0;
    return A.jeu({ dit: 'Tu as ouvert les quatre portes. Maintenant, recule d’un pas pour tout voir ensemble !',
      svg: function () { return I.recul(id, v, q.voisin, P.NOMS, P.TONS); },
      curseur: function () { return { min: 0, max: 100, v: v, nom: 'Reculer', dit: v < 40 ? 'Tout près' : v < 90 ? 'Un peu plus loin' : 'On voit tout' }; },
      regle: function (y, l) { v = A.borne(Math.round(y), 0, 100); if (!l) return null; if (v < 90) return dire('Encore un peu : quelque chose apparaît.'); v = 100; this.fini = true; return dire('De loin, on voit l’ensemble.', 'juste'); },
      suite: function () { return { v: 100 }; } });
  };
  var O = { G: G, cree: function (id, porte, alea) { return G[porte](id, { alea: alea || Math.random }); } };
  if (typeof module !== 'undefined') module.exports = O; else racine.PortesGestes = O;
})(typeof window !== 'undefined' ? window : globalThis);
