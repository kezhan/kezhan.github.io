/* Les gestes des quatre portes, dans la forme des machines de gestes.js. Deux par porte, choisis dans portes.js (geste) : retourner les étiquettes ou relier un mot à son sens (le mot) ; remettre trois moments dans l'ordre ou trouver l'intrus (l'histoire) ; poser l'objet sur la ligne du temps ou choisir une époque à la fenêtre (le moment) ; tirer le rideau ou frotter l'image (l'effet). Et reculer d'un pas quand tout est ouvert. Rien ne s'y rate : une erreur explique, et l'on continue. */
(function (racine) {
  'use strict';
  var N = typeof require === 'function' && typeof module !== 'undefined', D = racine.Dessins || require('../jeu-musee/dessins.js'), X = racine.Objets || require('./objets.js'), P = racine.Portes || (N && require('./portes.js')), I = racine.PortesImages || (N && require('./portes-images.js')), A = (racine.Gestes || require('./gestes.js')).aides;
  var K = '#2b2340', r = D.r, c = D.c, p = D.p, en = D.en, t = X.M.t, Z = A.Z, dire = A.dire, saute = A.saute, G = {};
  function lignes(m, max) { var l = ['']; m.replace(/« /g, '«\u00a0').replace(/ ([»?!:;])/g, '\u00a0$1').split(' ').forEach(function (w) { var d = l[l.length - 1]; if (d && (d + ' ' + w).length > max && !/^[?!:»;]/.test(w)) l.push(w); else l[l.length - 1] = d ? d + ' ' + w : w; }); return l; }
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
        return s + l.map(function (i, j) { var y = 54 + j * 96, f = i < n, L = lignes(q.ordre[i], 22), w = r(12, y - 42, 336, 84, 16, f ? '#ffe27a' : '#fffaf0', '#b8642a', 4) + c(46, y, 23, f ? '#b8642a' : '#fff', '#b8642a', 4) + t(46, y + 11, 31, f ? i + 1 : '?', f ? '#fff' : '#b8642a') + L.map(function (m, a) { return t(208, y + 8 + (a - (L.length - 1) / 2) * 25, 21.5, m, K); }).join(''); return f && i === n - 1 ? saute(w) : w; }).join('');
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

  /* ---------- quatre autres gestes : relier, trouver l'intrus, regarder par la fenêtre, frotter l'image ---------- */
  G.relier = function (id, o) {
    var q = P.P[id].mot, k = q.pieces.length, l = D.melange(q.pieces.map(function (e, i) { return i; }).concat(q.leurre ? [9] : []), o.alea), n = 0;
    function sens(i) { return i === 9 ? q.leurre : q.pieces[i][1]; }
    return A.jeu({ dit: 'Un mot, et plusieurs sens. Lequel va avec « ' + q.pieces[0][0] + ' » ?', lire: l.map(sens).join(' ? ') + ' ?',
      svg: function () {
        var e = q.pieces[Math.min(n, k - 1)], s = D.fond('prl', ['#fbeaf4', '#e6bcd6']) + p('M180 70V286', '', '#b0508f', 6, 'stroke-dasharray="1 13"') + r(14, 6, 332, 70, 16, '#b0508f', K, 3) + t(180, this.fini ? 52 : 40, e[0].length > 12 ? 28 : 34, this.fini ? 'Chaque mot a son sens !' : e[0], '#fff') + (this.fini ? '' : t(180, 65, 17, e[2], '#ffe0f2'));
        return s + l.map(function (i, j) { var y = 118 + j * 70, f = i < n, w = r(22, y - 32, 316, 64, 16, f ? '#ffe27a' : '#fffaf0', '#b0508f', 4) + (f ? t(180, y - 8, 18, q.pieces[i][0], '#8a3a6c') + t(180, y + 20, 23, sens(i), K) : c(44, y, 9, '#fff', '#b0508f', 4) + t(190, y + 8, 23, sens(i), K)); return f && i === n - 1 ? saute(w) : w; }).join('');
      },
      zones: function () { return l.map(function (i, j) { return i < n ? null : Z(i, sens(i), 180, 118 + j * 70, 320, 66); }).filter(Boolean); },
      touche: function (i) { i = +i; if (l.indexOf(i) < 0 || i < n) return null; if (i !== n) return dire(i === 9 ? '« ' + maj(q.leurre) + ' » ? Cela y ressemble peut-être, mais non. Cherche encore.' : '« ' + maj(sens(i)) + ' », c’est le sens d’un autre mot. Cherche encore.', 'non'); n++; if (n === k) { this.fini = true; return dire(maj(q.pieces[i][0]) + ' : ' + sens(i) + '.', 'juste'); } return dire(maj(q.pieces[i][0]) + ' : ' + sens(i) + '. Et « ' + q.pieces[n][0] + ' » ?', 'papier'); },
      suite: function () { return String(n); } });
  };
  G.intrus = function (id, o) {
    var q = P.P[id].histoire, T = q.ordre.concat(q.intrus), l = D.melange([0, 1, 2, 3], o.alea), vrais = [];
    return A.jeu({ dit: 'Trois de ces moments sont vrais. Un seul n’a jamais existé : trouve l’intrus !', lire: l.map(function (i) { return T[i]; }).join('. ') + '.',
      svg: function () {
        var fin = this.fini, m = fin ? [0, 1, 2, 3] : l;
        return D.fond('pin', ['#fdeed8', '#ecc393']) + m.map(function (i, j) { var y = 40 + j * 73, v = fin ? i < 3 : vrais.indexOf(i) >= 0, x = fin && i === 3, L = lignes(T[i], 25), w = r(12, y - 33, 336, 66, 16, x ? '#e6dcd2' : v ? '#ffe27a' : '#fffaf0', x ? '#9a8a7c' : '#b8642a', 4) + c(44, y, 20, x ? '#c23a22' : v ? '#b8642a' : '#fff', x ? '#c23a22' : '#b8642a', 4) + (x ? p('M36 ' + (y - 8) + 'l16 16m0 -16l-16 16', '', '#fff', 5) : fin ? t(44, y + 10, 27, i + 1, '#fff') : v ? p('M35 ' + y + 'l7 8l12 -15', '', '#fff', 5) : t(44, y + 10, 27, '?', '#b8642a')) + L.map(function (z, a) { return t(206, y + 7 + (a - (L.length - 1) / 2) * 24, 20.5, z, x ? '#7a6a5e' : K); }).join('') + (x ? p('M80 ' + y + 'H334', '', '#c23a22', 3) : ''); return x ? saute(w) : w; }).join('');
      },
      zones: function () { return l.map(function (i, j) { return vrais.indexOf(i) >= 0 ? null : Z(i, T[i], 180, 40 + j * 73, 340, 68); }).filter(Boolean); },
      touche: function (i) { i = +i; if (!(i >= 0 && i < 4) || vrais.indexOf(i) >= 0) return null; if (i < 3) { vrais.push(i); return dire('« ' + T[i] + ' » : si, c’est vrai ! ' + (vrais.length === 3 ? 'Il ne reste que l’intrus.' : 'L’intrus est ailleurs.'), 'non'); } this.fini = true; return dire(q.faux, 'juste'); },
      suite: function () { return '3'; } });
  };
  G.fenetres = function (id, o) {
    var q = P.P[id].moment, vrai = I.x(q.an), d = XS.map(function (a, i) { return [Math.abs(a - vrai), i]; }).sort(function (a, b) { return a[0] - b[0]; }), bon = d[0][1], l = [bon].concat(D.melange(d.slice(d[1][0] < 48 ? 2 : 1).map(function (e) { return e[1]; }), o.alea).slice(0, 2)).sort(function (a, b) { return a - b; }), vus = [];
    return A.jeu({ dit: q.q, lire: 'Regarde par les fenêtres : ' + l.map(function (i) { return NOMS[i]; }).join(' ? ') + ' ?',
      svg: function () { return this.fini ? I.ligne(id, vrai, vrai, q.dit) : I.fenetres(id, l, vus); },
      zones: function () { return l.map(function (i, j) { return vus.indexOf(i) >= 0 ? null : Z(i, NOMS[i], 62 + j * 118, 118, 114, 200); }).filter(Boolean); },
      touche: function (i) { i = +i; if (l.indexOf(i) < 0 || vus.indexOf(i) >= 0) return null; if (i !== bon) { vus.push(i); return dire(maj(NOMS[i]) + ' ? Non, c’est ' + (i < bon ? 'venu plus tard.' : 'arrivé avant.') + ' Regarde une autre fenêtre.', 'non'); } this.fini = true; return dire('Oui, ' + NOMS[i] + ' : ' + q.dit + ' !', 'juste'); },
      suite: function () { return String(bon); } });
  };
  G.buee = function (id) {
    var q = P.P[id].effet, vu = [];
    return A.jeu({ dit: 'Voici l’avant. Frotte l’image avec ton doigt pour découvrir l’après !', frotte: true,
      svg: function () { return I.buee(id, this.fini ? [0, 1, 2, 3, 4, 5] : vu, q.avant, q.apres); },
      zones: function () { return [0, 1, 2, 3, 4, 5].filter(function (i) { return vu.indexOf(i) < 0; }).map(function (i) { return Z(i, 'frotter le morceau ' + (i + 1), 60 + (i % 3) * 120, 75 + Math.floor(i / 3) * 150, 118, 148); }); },
      touche: function (i) { i = +i; if (!(i >= 0 && i < 6) || vu.indexOf(i) >= 0) return null; vu.push(i); if (vu.length === 6) { this.fini = true; return dire('Avant : ' + q.avant + '. Après : ' + q.apres + '.', 'juste'); } return dire(vu.length < 3 ? 'Tiens, autre chose apparaît ! Frotte encore.' : 'On devine presque tout. Frotte le reste !', 'goutte'); },
      suite: function () { return String([0, 1, 2, 3, 4, 5].filter(function (i) { return vu.indexOf(i) < 0; })[0]); } });
  };

  G.recul = function (id) {
    var q = P.P[id], v = 0;
    return A.jeu({ dit: 'Tu as ouvert les quatre portes. Maintenant, recule d’un pas pour tout voir ensemble !',
      svg: function () { return I.recul(id, v, q.voisin, P.NOMS, P.TONS); },
      curseur: function () { return { min: 0, max: 100, v: v, nom: 'Reculer', dit: v < 40 ? 'Tout près' : v < 90 ? 'Un peu plus loin' : 'On voit tout' }; },
      regle: function (y, l) { v = A.borne(Math.round(y), 0, 100); if (!l) return null; if (v < 90) return dire('Encore un peu : quelque chose apparaît.'); v = 100; this.fini = true; return dire('De loin, on voit l’ensemble.', 'juste'); },
      suite: function () { return { v: 100 }; } });
  };
  function lequel(id, porte) { var d = P.P[id] && P.P[id][porte]; return (d && d.geste) || porte; }      // le geste d'une porte : le sien, ou celui de toujours
  var O = { G: G, lequel: lequel, cree: function (id, porte, alea) { return G[lequel(id, porte)](id, { alea: alea || Math.random }); } };
  if (typeof module !== 'undefined') module.exports = O; else racine.PortesGestes = O;
})(typeof window !== 'undefined' ? window : globalThis);
