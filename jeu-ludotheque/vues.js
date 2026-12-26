// La ludothèque : le dessin de chaque plateau. Une vue ne décide de rien : elle reçoit une position (regles.js) et rend
// le HTML du plateau. Tout ce qui se touche est un bouton qui porte une clé (data-c) : jeu.js compare ces clés aux
// « touches » des coups permis, éclaire celles qui sont possibles et joue le coup quand la suite est complète.
//   dessiner(s, x)   le plateau ; x.fin (la fin de partie ou null), x.pre (les clés déjà touchées), x.restants (les coups
//                    qui commencent par ces clés), x.age, x.voit(j) (le joueur j voit-il sa main ?), x.lance (dé lancé ?)
//   dit(s, x)        la consigne du moment, en une phrase
//   score(s, j)      ce que montre l'étiquette du joueur j
//   pourquoi(s, c, x) si on touche la clé c et que ce n'est pas permis : l'explication (ou rien)
(function () {
  'use strict';
  var R = window.Regles, P = window.Dessins, N = ['Soleil', 'Lune'], V = {};
  function pl(n, mot, pluriel) { return n + '\u00a0' + (n > 1 ? pluriel || mot + 's' : mot); }
  function b(cle, classe, label, dedans, style) { return '<button type="button" class="' + classe + '" data-c="' + cle + '" aria-label="' + label + '"' + (style ? ' style="' + style + '"' : '') + '>' + (dedans || '') + '</button>'; }
  function de(j) { return j === 0 ? 'de Soleil' : 'de Lune'; }

  /* ───────── morpion ───────── */
  V.morpion = {
    ra: [1, 1],
    dessiner: function (s, x) {
      var h = '<div class="g3">', L = x.fin && x.fin.ligne || [];
      for (var i = 0; i < 9; i++) {
        var v = s.g[i];
        h += b('c' + i, 'case' + (L.indexOf(i) >= 0 ? ' gagne' : ''), 'Ligne ' + (Math.floor(i / 3) + 1) + ', colonne ' + (i % 3 + 1) + ' : ' + (v < 0 ? 'vide' : 'pion ' + de(v)),
          v < 0 ? '' : '<span class="pose' + (s.der === i ? ' neuf' : '') + '">' + P.pion(v) + '</span>');
      }
      return h + '</div>';
    },
    dit: function () { return 'Pose un pion dans une case vide. Il en faut trois alignés.'; },
    score: function () { return ''; },
    pourquoi: function (s, c) { return s.g[+c.slice(1)] >= 0 ? 'Cette case est déjà prise.' : ''; }
  };

  /* ───────── quatre en ligne ───────── */
  V.quatre = {
    ra: [7 / 6, 7 / 6],
    dessiner: function (s, x) {
      var h = '<div class="q4">', L = x.fin && x.fin.ligne || [];
      for (var c = 0; c < 7; c++) {
        var col = '';
        for (var r = 5; r >= 0; r--) {
          var i = r * 7 + c, v = s.g[i];
          col += '<span class="trou' + (L.indexOf(i) >= 0 ? ' gagne' : '') + '">' + (v < 0 ? '' : '<span class="pose' + (s.der === i ? ' tombe' : '') + '" style="--de:' + (6 - r) + '">' + P.pion(v) + '</span>') + '</span>';
        }
        h += b('k' + c, 'col', 'Colonne ' + (c + 1) + ' : ' + (s.h[c] === 6 ? 'pleine' : pl(s.h[c], 'pion')), col);
      }
      return h + '</div>';
    },
    dit: function (s) { var n = s.besoin[s.tour]; return 'Choisis une colonne : ton pion tombe tout en bas. Aligne ' + (n === 3 ? 'trois' : 'quatre') + ' pions.'; },
    score: function (s, j) { return s.besoin[j] === 3 ? '3 suffisent' : ''; },
    pourquoi: function (s, c) { return s.h[+c.slice(1)] === 6 ? 'Cette colonne est pleine.' : ''; }
  };

  /* ───────── dames ───────── */
  V.dames = {
    ra: [1, 1],
    dessiner: function (s) {
      var h = '<div class="damier">', d = s.der || { ch: [], pris: [] };
      for (var i = 0; i < 36; i++) {
        var r = Math.floor(i / 6), c = i % 6, v = s.b[i];
        if ((r + c) % 2 === 0) { h += '<span class="cl"></span>'; continue; }
        var j = R.dames.proprio(v), arrive = d.ch.length && d.ch[d.ch.length - 1] === i;
        h += b('c' + i, 'cf' + (d.ch.indexOf(i) >= 0 ? ' dernier' : '') + (d.pris.indexOf(i) >= 0 ? ' prise' : ''),
          'Ligne ' + (r + 1) + ', colonne ' + (c + 1) + ' : ' + (!v ? 'vide' : (v % 2 ? 'pion ' : 'dame ') + de(j)),
          v ? '<span class="pose' + (arrive ? ' neuf' : '') + '">' + P.pion(j, v % 2 === 0) + '</span>' : '');
      }
      return h + '</div>';
    },
    dit: function (s, x) {
      var cs = R.dames.coups(s), prise = cs.length && cs[0].pris.length;
      if (x.pre.length) return prise ? 'Saute par-dessus le pion : touche la case vide derrière lui.' : 'Touche la case où il va.';
      return prise ? 'Tu peux prendre, donc tu dois prendre : touche le pion qui saute.' : 'Touche un de tes pions, puis la case où il va.';
    },
    score: function (s, j) { return pl(s.b.filter(function (v) { return v && R.dames.proprio(v) === j; }).length, 'pion'); },
    pourquoi: function (s, c, x) {
      var i = +c.slice(1), v = s.b[i], cs = R.dames.coups(s), prise = cs.length && cs[0].pris.length;
      if (v && R.dames.proprio(v) !== s.tour) return 'Ce pion est à ' + N[1 - s.tour] + '.';
      if (v) return prise ? 'La prise est obligatoire : c’est un autre pion qui doit sauter.' : 'Ce pion est bloqué pour l’instant.';
      return x.pre.length ? (prise ? 'Il faut sauter par-dessus un pion de ' + N[1 - s.tour] + '.' : 'Ton pion ne peut pas aller là : une seule case, en biais.') : 'Touche d’abord un de tes pions.';
    }
  };

  /* ───────── Nim ───────── */
  var CAILLOU = '<svg viewBox="0 0 60 50" aria-hidden="true"><ellipse cx="30" cy="30" rx="26" ry="18" fill="#9aa7b0"/><ellipse cx="30" cy="25" rx="26" ry="19" fill="#e8eef2" stroke="#3a2a1c" stroke-width="3.5"/><path d="M14 20q8 -8 20 -7" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/></svg>';
  V.nim = {
    ra: [1.7, 0.95],
    dessiner: function (s) {
      var h = '<div class="tas">';
      for (var i = 0; i < s.depart; i++) {
        var pris = i >= s.n, vient = pris && i < s.n + s.der;
        h += b('s' + i, 'caillou' + (pris ? vient ? ' vient' : ' pris' : ''), pris ? 'Caillou déjà pris' : i >= s.n - s.max ? 'Prendre ' + pl(s.n - i, 'caillou', 'cailloux') : 'Caillou', CAILLOU, '--t:' + ((i * 37) % 30 - 15) + 'deg');
      }
      return h + '</div><p class="reste">' + (s.n ? 'Il reste <b>' + s.n + '</b> ' + (s.n > 1 ? 'cailloux' : 'caillou') : 'Il ne reste plus rien') + '</p>';
    },
    dit: function (s) { return 'Prends ' + (s.max === 3 ? '1, 2 ou 3' : 'de 1 à ' + s.max) + ' cailloux par le bout. Qui prend le dernier gagne.'; },
    score: function () { return ''; },
    pourquoi: function (s, c) { return +c.slice(1) < s.n ? 'Pas plus de ' + ['trois', 'quatre', 'cinq', 'six'][s.max - 3] + ' cailloux à la fois, et toujours par le bout.' : ''; }
  };

  /* ───────── awalé ───────── */
  function graines(n) {
    var h = '', m = Math.min(n, 14);
    for (var k = 0; k < m; k++) { var a = k * 2.4, r = Math.sqrt((k + 0.5) / Math.max(m, 4)) * 30; h += '<i style="left:' + (50 + Math.cos(a) * r).toFixed(1) + '%;top:' + (46 + Math.sin(a) * r).toFixed(1) + '%"></i>'; }
    return '<span class="graines">' + h + '</span><b>' + n + '</b>';
  }
  V.awale = {
    ra: [2.35, 1.3],
    dessiner: function (s) {
      var d = s.der || { a: -1, seme: [], pris: [] }, gr = s.f && s.f.greniers || s.gr;
      function trou(i) {
        var j = i < 6 ? 0 : 1, k = j === 0 ? i + 1 : i - 5;
        return b('t' + i, 'trou j' + j + (d.a === i ? ' parti' : '') + (d.pris.indexOf(i) >= 0 ? ' recolte' : d.seme.indexOf(i) >= 0 ? ' seme' : ''), 'Trou ' + k + ' ' + de(j) + ' : ' + pl(s.t[i], 'graine'), graines(s.f && s.f.partage ? 0 : s.t[i]));
      }
      function grenier(j) { return '<div class="grenier j' + j + '" role="img" aria-label="Grenier ' + de(j) + ' : ' + pl(gr[j], 'graine') + '">' + P.embleme(j) + graines(gr[j]) + '</div>'; }
      var h = '<div class="awale">' + grenier(1) + '<div class="trous">', i;
      for (i = 11; i >= 6; i--) h += trou(i);
      for (i = 0; i < 6; i++) h += trou(i);
      return h + '<span class="sens" aria-hidden="true">↺</span></div>' + grenier(0) + '</div>';
    },
    dit: function (s) { return 'Choisis un de tes trous' + (s.tour === 0 ? ', en bas' : ', en haut') + ' : ses graines se sèment une par une, en tournant.'; },
    score: function (s, j) { return pl((s.f && s.f.greniers || s.gr)[j], 'graine'); },
    pourquoi: function (s, c) {
      var i = +c.slice(1), j = i < 6 ? 0 : 1;
      if (j !== s.tour) return 'Ce trou est à ' + N[j] + '. Les tiens sont ' + (s.tour === 0 ? 'en bas.' : 'en haut.');
      if (!s.t[i]) return 'Ce trou est vide.';
      return N[1 - s.tour] + ' n’a plus de graines : choisis un trou qui lui en donne.';
    }
  };

  /* ───────── moulin ───────── */
  var TRAITS = '<svg class="traits" viewBox="-0.5 -0.5 7 7" aria-hidden="true"><g fill="none" stroke-linecap="round"><path d="M0 0h6v6h-6zM1 1h4v4h-4zM2 2h2v2h-2zM3 0v2M3 4v2M0 3h2M4 3h2"/></g></svg>';
  function attendRetrait(x) { var c = x.restants && x.restants[0]; return !!c && c.x >= 0 && x.pre.length === (c.de >= 0 ? 2 : 1); }
  V.moulin = {
    ra: [1, 1],
    dessiner: function (s, x) {
      var p = s.p.slice(), d = s.der || { de: -1, a: -1, x: -1 }, forme = [], h = '<div class="moulin">' + TRAITS;
      if (attendRetrait(x)) {   // le pion vient d'être posé : on le montre à sa place pendant qu'on choisit le pion à retirer
        var c = x.restants[0]; if (c.de >= 0) p[c.de] = -1; p[c.a] = s.tour;
        R.moulin.MOULINS.forEach(function (m) { if (m.indexOf(c.a) >= 0 && m.every(function (q) { return p[q] === s.tour; })) forme = forme.concat(m); });
        d = { de: c.de, a: c.a, x: -1 };
      } else if (d.moulin) R.moulin.MOULINS.forEach(function (m) { if (m.indexOf(d.a) >= 0 && m.every(function (q) { return p[q] === p[d.a]; })) forme = forme.concat(m); });
      for (var i = 0; i < 24; i++) {
        var xy = R.moulin.XY[i], v = p[i];
        h += b('p' + i, 'point' + (d.a === i ? ' dernier' : '') + (d.de === i ? ' quitte' : '') + (d.x === i ? ' prise' : '') + (forme.indexOf(i) >= 0 ? ' forme' : ''),
          'Point ' + (i + 1) + ' : ' + (v < 0 ? 'libre' : 'pion ' + de(v)), v < 0 ? '' : '<span class="pose' + (d.a === i ? ' neuf' : '') + '">' + P.pion(v) + '</span>', '--x:' + xy[0] + ';--y:' + xy[1]);
      }
      return h + '</div>';
    },
    dit: function (s, x) {
      var ph = R.moulin.phase(s, s.tour);
      if (attendRetrait(x)) return 'Un moulin ! Retire un pion de ' + N[1 - s.tour] + '.';
      if (ph === 'pose') return 'Pose un pion sur un point libre. Trois pions sur un trait font un moulin.';
      if (x.pre.length) return ph === 'vol' ? 'Touche le point où il saute.' : 'Glisse-le vers un point voisin libre.';
      return ph === 'vol' ? 'Il te reste trois pions : ils peuvent sauter où ils veulent !' : 'Touche un de tes pions, puis un point voisin libre.';
    },
    score: function (s, j) { return s.main[j] ? 'à poser\u00a0: ' + s.main[j] : pl(s.reste[j], 'pion'); },
    pourquoi: function (s, c, x) {
      var i = +c.slice(1), v = s.p[i], ph = R.moulin.phase(s, s.tour);
      if (attendRetrait(x)) return v === 1 - s.tour ? 'Ce pion est dans un moulin : il est protégé.' : 'Retire un pion de ' + N[1 - s.tour] + '.';
      if (ph === 'pose') return v >= 0 ? 'Ce point est déjà pris.' : '';
      if (v === 1 - s.tour) return 'Ce pion est à ' + N[v] + '.';
      if (v === s.tour) return 'Ce pion est bloqué : aucun point voisin n’est libre.';
      return x.pre.length ? 'Trop loin : un pion glisse seulement jusqu’au point voisin, le long d’un trait.' : 'Touche d’abord un de tes pions.';
    }
  };

  /* ───────── mémoire ───────── */
  V.memoire = {
    ra: function (s) { return s.c.length > 12 ? [5 / 4, 4 / 5] : [4 / 3, 3 / 4]; },
    dessiner: function (s, x) {
      var h = '<div class="cartes" data-n="' + s.c.length + '">';
      for (var i = 0; i < s.c.length; i++) {
        var e = s.e[i], rate = x.montreRate && s.rate && s.rate.indexOf(i) >= 0, face = e || i === s.o || rate, nom = P.MOTIFS[s.c[i]].nom;
        h += b('m' + i, 'carte' + (face ? ' face' : '') + (e ? ' gagnee j' + (e - 1) : '') + (rate ? ' ratee' : '') + (face && s.der === i ? ' neuf' : ''),
          'Carte ' + (i + 1) + ' : ' + (e ? nom + ', paire ' + de(e - 1) : face ? nom : 'cachée'), face ? P.motif(s.c[i]) + (e ? '<span class="a-qui">' + P.embleme(e - 1) + '</span>' : '') : P.DOS);
      }
      return h + '</div>';
    },
    dit: function (s) { return s.o < 0 ? 'Retourne une carte.' : 'Retourne une deuxième carte : cherche la même image !'; },
    score: function (s, j) { return pl(s.sc[j] + s.bonus[j], 'paire'); },
    pourquoi: function (s, c) { var i = +c.slice(1); return s.e[i] ? 'Cette paire est déjà gagnée.' : i === s.o ? 'Celle-ci est déjà retournée : choisis-en une autre.' : ''; }
  };

  /* ───────── dominos ───────── */
  V.dominos = {
    ra: null,   // les dominos prennent toute la place
    dessiner: function (s, x) {
      var G = s.ch.length ? s.ch[0][0] : -1, D = s.ch.length ? s.ch[s.ch.length - 1][1] : -1;
      function main(j) {
        var m = s.mains[j], h = '<div class="main j' + j + (x.voit(j) ? ' ouverte' : ' fermee') + '" role="group" aria-label="La main ' + de(j) + ' : ' + pl(m.length, 'domino') + '">' + '<span class="qui">' + P.embleme(j) + '</span>';
        m.forEach(function (d, i) {
          var neuf = s.der && s.der.pioche && s.der.j === j && i === m.length - 1 ? ' neuf' : '';
          h += x.voit(j) ? b('d' + i, 'tuile' + neuf, 'Domino ' + d[0] + ' et ' + d[1], P.domino(d[0], d[1], false, true)) : '<span class="tuile dos' + neuf + '">' + P.domino(0, 0, true, true) + '</span>';
        });
        return h + '</div>';
      }
      var h = main(1) + '<div class="table"><div class="chaine">' + (s.ch.length ? b('bg', 'bout', 'Poser à ce bout, contre le ' + G, '<span>' + G + '</span>') : '<span class="vide">La table est vide</span>');
      s.ch.forEach(function (d, i) {
        var neuf = s.der && !s.der.pioche && !s.der.passe && i === (s.der.cote === 'g' ? 0 : s.ch.length - 1);
        h += '<span class="tuile' + (neuf ? ' neuf' : '') + (i === 0 ? ' prem' : '') + (i === s.ch.length - 1 ? ' dern' : '') + '" role="img" aria-label="' + d[0] + ' et ' + d[1] + '">' + P.domino(d[0], d[1]) + '</span>';
      });
      h += (s.ch.length ? b('bd', 'bout', 'Poser à ce bout, contre le ' + D, '<span>' + D + '</span>') : '') + '</div>';
      h += b('pioche', 'pioche' + (s.pioche.length ? '' : ' vide'), 'La pioche : ' + pl(s.pioche.length, 'domino'), '<span class="pile">' + P.domino(0, 0, true) + '</span><b>' + s.pioche.length + '</b>') + '</div>';
      return h + main(0);
    },
    apres: function (el, s) {   // la chaîne rétrécit quand elle s'allonge, pour tenir sur la table
      var ch = el.querySelector('.chaine'), t = el.querySelector('.table'); if (!ch || !t) return;
      var W = ch.clientWidth, H = t.clientHeight - 8, n = s.ch.length + 1.2, w = 96;
      for (; w > 30; w -= 2) { var parRangee = Math.floor(W / (w + 4)); if (parRangee >= 1 && Math.ceil(n / parRangee) * (w / 2 + 6) <= H) break; }
      ch.style.setProperty('--dw', w + 'px');
    },
    dit: function (s, x) {
      var cs = R.dominos.coups(s);
      if (cs[0] && cs[0].pioche) return 'Aucun de tes dominos ne va : touche la pioche.';
      if (cs[0] && cs[0].passe) return 'Tu ne peux pas jouer et la pioche est vide : tu passes ton tour.';
      if (x.pre.length) return 'De quel côté ? Touche un bout de la chaîne.';
      if (!s.ch.length) return 'Pose le domino que tu veux.';
      var G = s.ch[0][0], D = s.ch[s.ch.length - 1][1];
      return 'Pose un domino qui porte un ' + G + (G !== D ? ' ou un ' + D : '') + '.' + (G && D ? '' : ' Zéro, c’est le côté vide.');
    },
    score: function (s, j) { return pl(s.mains[j].length, 'domino'); },
    pourquoi: function (s, c) {
      var cs = R.dominos.coups(s);
      if (c === 'pioche') return !s.pioche.length ? 'La pioche est vide.' : cs[0] && !cs[0].pioche ? 'Tu peux poser un domino : pas besoin de piocher.' : '';
      if (c.charAt(0) !== 'd' || !s.ch.length) return '';
      var G = s.ch[0][0], D = s.ch[s.ch.length - 1][1];
      return 'Ce domino n’a ' + (G !== D ? 'ni ' + G + ' ni ' + D : 'pas de ' + G) + '.' + (cs[0] && cs[0].pioche ? ' Touche la pioche.' : '');
    }
  };

  /* ───────── petits chevaux ───────── */
  function hXY(s, k) {   // la case k de la piste : on part du coin en bas à gauche et on monte, dans le sens des aiguilles d'une montre
    var n = s.piste / 4 + 1;
    if (k < n) return [0, n - 1 - k];
    if (k < 2 * n - 1) return [k - n + 1, 0];
    if (k < 3 * n - 2) return [n - 1, k - 2 * n + 2];
    return [4 * n - 4 - k, n - 1];
  }
  function hPlace(s, j, k, p) {
    var n = s.piste / 4 + 1, xy;
    if (p < 0) xy = [1.05, n - 2.05 - k * 0.95];
    else if (p >= s.piste) xy = [2 + k * 0.95, n - 2.05];
    else return hXY(s, R.chevaux.caseDe(s, j, p));
    return j === 0 ? xy : [n - 1 - xy[0], n - 1 - xy[1]];
  }
  V.chevaux = {
    ra: [1, 1],
    dessiner: function (s, x) {
      var n = s.piste / 4 + 1, h = '<div class="piste" style="--n:' + n + '">', cibles = {}, d = s.der || {}, k, j;
      if (x.lance && !x.fin) R.chevaux.coups(s).forEach(function (c) { if (!c.passe) { var q = s.ch[s.tour][c.c] + s.de; if (q < s.piste) cibles[R.chevaux.caseDe(s, s.tour, q)] = 1; } });
      for (k = 0; k < s.piste; k++) { var xy = hXY(s, k); h += '<span class="pcase' + (k === 0 ? ' porte j0' : k === s.piste / 2 ? ' porte j1' : '') + (cibles[k] ? ' cible j' + s.tour : '') + '" style="--x:' + xy[0] + ';--y:' + xy[1] + '">' + (k === 0 ? '▲' : k === s.piste / 2 ? '▼' : '') + '</span>'; }
      for (j = 0; j < 2; j++) for (k = 0; k < 2; k++) {
        var a = hPlace(s, j, k, -1), z = hPlace(s, j, k, s.piste);
        h += '<span class="niche ecurie j' + j + '" style="--x:' + a[0] + ';--y:' + a[1] + '"></span><span class="niche arrivee j' + j + '" style="--x:' + z[0] + ';--y:' + z[1] + '">★</span>';
      }
      h += b('de', 'lede' + (x.lance ? '' : ' alancer j' + s.tour), x.lance ? 'Le dé : ' + s.de : 'Lancer le dé', P.de(x.lance ? s.de : 0), '--x:' + (n - 1) / 2 + ';--y:' + (n - 1) / 2);
      for (j = 0; j < 2; j++) for (k = 0; k < 2; k++) {
        var p = s.ch[j][k], q = hPlace(s, j, k, p), bouge = d.j === j && d.c === k && !d.passe, rentre = d.j === 1 - j && d.pris === k;
        h += b('h' + j + k, 'monture j' + j + (bouge ? ' saute' : '') + (rentre ? ' rentre' : '') + (p >= s.piste ? ' arrive' : ''),
          'Cheval ' + (k + 1) + ' ' + de(j) + ' : ' + (p < 0 ? 'à l’écurie' : p >= s.piste ? 'arrivé' : 'sur la piste, encore ' + pl(s.piste - p, 'case')), P.cheval(j), '--x:' + q[0] + ';--y:' + q[1]);
      }
      return h + '</div>';
    },
    dit: function (s, x) {
      if (!x.lance) return 'Touche le dé pour le lancer.';
      var cs = R.chevaux.coups(s);
      if (cs[0] && cs[0].passe) return 'Tu as fait ' + s.de + ', mais aucun cheval ne peut avancer : tu passes ton tour.';
      return 'Tu as fait ' + s.de + '. Touche le cheval que tu veux avancer de ' + pl(s.de, 'case') + '.' + (s.de === 6 ? ' Et tu rejoueras !' : '');
    },
    score: function (s, j) { return 'arrivés\u00a0: ' + s.ch[j].filter(function (p) { return p >= s.piste; }).length; },
    pourquoi: function (s, c, x) {
      if (c.charAt(0) !== 'h') return '';
      var j = +c.charAt(1), k = +c.charAt(2);
      if (j !== s.tour) return 'Ce cheval est à ' + N[j] + '.';
      if (!x.lance) return 'Lance d’abord le dé.';
      return s.ch[j][k] >= s.piste ? 'Ce cheval est déjà arrivé.' : 'Il tomberait sur ton autre cheval : avance l’autre.';
    }
  };

  window.Vues = V;
})();
