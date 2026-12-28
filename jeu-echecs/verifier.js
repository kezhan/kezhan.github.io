// node verifier.js : teste le moteur (nombres de coups connus) puis vérifie que chaque défi est résoluble, et que les
// mauvaises réponses existent bien (sinon le défi n'apprend rien). Sort avec un code d'erreur au moindre écart.
'use strict';
var E = require('./moteur.js'), D = require('./grands.js'), T = require('./tactique.js'), P = require('./problemes.js');
var erreurs = 0;
function dire(ok, texte) { if (!ok) erreurs++; console.log((ok ? '  ok  ' : ' RATÉ ') + texte); }
function nom(s, i) { return 'abcdefgh'.charAt(i % s.w) + (s.h - Math.floor(i / s.w)); }
function coup(s, m) { return m.t + nom(s, m.de) + (m.prise ? 'x' : '-') + nom(s, m.a) + (m.promo ? '=' + m.promo : ''); }

console.log('=== moteur : nombre de positions (perft) ===');
[['départ', E.DEPART, [20, 400, 8902, 197281]],
  ['roques, clouages', 'r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1', [48, 2039, 97862]],
  ['prise en passant', '8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1', [14, 191, 2812, 43238]],
  ['promotions', 'r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1', [6, 264, 9467]],
  ['promotion avec échec', 'rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8', [44, 1486, 62379]]
].forEach(function (t) {
  var s = E.depuisFEN(t[1]), r = t[2].map(function (_, i) { return E.perft(s, i + 1); });
  dire(r.join() === t[2].join(), t[0] + ' : ' + r.join(' ') + ' (attendu ' + t[2].join(' ') + ')');
});
(function () {
  var mat = E.depuisFEN('rnb1kbnr/pppp1ppp/8/4p3/6Pq/5P2/PPPPP2P/RNBQKBNR w KQkq - 1 3');
  dire(E.statut(mat) === 'mat', 'le mat du lion est reconnu comme un mat');
  dire(E.statut(E.depuisFEN('7k/5Q2/6K1/8/8/8/8/8 b - - 0 1')) === 'pat', 'un pat est reconnu comme un pat');
  dire(E.statut(E.depuisFEN('7k/8/6K1/8/8/8/8/8 b - - 0 1')) === 'nulle', 'roi contre roi : partie nulle');
  dire(E.statut(E.depuisFEN('7k/8/6K1/8/8/8/8/B1b5 b - - 0 1')) === 'nulle' && E.statut(E.depuisFEN('7k/8/6K1/8/8/8/8/Bb6 b - - 0 1')) === '', 'fou contre fou : partie nulle s’ils sont sur la même couleur, pas sinon');
  dire(E.jouer(E.depuisFEN(E.DEPART), { de: 52, a: 36, t: 'P', double: true }).ep === -1, 'un pas double sans pion adverse à côté : pas de case « en passant »');
  dire(E.statut(E.depuisFEN('7k/8/6K1/8/8/8/8/R7 b - - 100 90')) === 'cinquante' && E.statut(E.depuisFEN('7k/8/6K1/8/8/8/8/R7 b - - 99 90')) === '', 'cinquante coups sans prise ni pion : partie nulle, pas avant');
  var roq = E.coups(E.depuisFEN('r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1'), 60).filter(function (m) { return m.roque; }).length;
  var roqAttaque = E.coups(E.depuisFEN('r3kr2/8/8/8/8/8/8/R3K2R w KQkq - 0 1'), 60).filter(function (m) { return m.roque; }).map(function (m) { return m.roque; }).join();
  var roqEchec = E.coups(E.depuisFEN('r3k3/8/8/8/8/8/4r3/R3K2R w KQkq - 0 1'), 60).filter(function (m) { return m.roque; }).length;
  dire(roq === 2 && roqAttaque === 'Q' && roqEchec === 0, 'roque : des deux côtés, jamais à travers une case attaquée, jamais en échec');
  var apresRoi = E.jouer(E.jouer(E.depuisFEN('r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1'), { de: 60, a: 52, t: 'K' }), { de: 4, a: 12, t: 'K' });
  dire(apresRoi.roque === '', 'roque : perdu pour de bon quand le roi a bougé');
  var ep = E.jouer(E.depuisFEN('4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1'), E.coups(E.depuisFEN('4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1'), 28).filter(function (m) { return m.ep; })[0]);
  dire(ep.sq[27] === null && ep.sq[19].t === 'P', 'prise en passant : le pion pris est enlevé');
})();

[4, 7].forEach(function (age) {
  console.log('\n=== ' + age + ' ans : ' + D[age].length + ' défis ===');
  dire(D[age].length >= 10, 'au moins 10 défis');
  var couverts = {};
  D.etapes[age].forEach(function (e) { for (var i = e.de; i <= e.a; i++) couverts[i] = (couverts[i] || 0) + 1; });
  dire(D[age].every(function (_, i) { return couverts[i] === 1; }), 'chaque défi est dans une étape et une seule');
  D[age].forEach(function (defi, i) {
    var titre = 'défi ' + (i + 1) + ' (' + defi.type + (defi.but ? ' ' + defi.but : '') + ')';
    var manches = defi.manches || [defi];
    if (defi.type !== 'partie') dire(typeof defi.retiens === 'string' && defi.retiens.length > 20, titre + ' : une phrase à retenir');
    if (defi.type === 'trouve') {
      // 200 tirages : la pièce cherchée est là une seule fois, le bon nombre de cartes, chaque pièce demandée « fois » fois, jamais deux fois de suite
      var bon = true, departs = {};
      for (var n = 0; n < 200; n++) {
        var t = D.tirer(defi), compte = {};
        departs[JSON.stringify(t[0])] = 1;
        t.forEach(function (m, k) {
          compte[m.cible] = (compte[m.cible] || 0) + 1;
          if (m.choix.length !== defi.choix || m.choix.filter(function (c) { return c === m.cible; }).length !== 1) bon = false;
          if (m.choix.some(function (c, j) { return m.choix.indexOf(c) !== j; })) bon = false;
          if (k && t[k - 1].cible === m.cible) bon = false;
        });
        if (t.length !== defi.parmi.length * defi.fois || defi.parmi.some(function (c) { return compte[c] !== defi.fois; })) bon = false;
      }
      dire(bon, titre + ' : ' + defi.parmi.length * defi.fois + ' manches de ' + defi.choix + ' cartes, la pièce cherchée y est une seule fois (200 tirages, ' + Object.keys(departs).length + ' premières manches différentes)');
      return;
    }
    if (defi.type === 'partie') {
      // une partie entière : l'adversaire du jeu (niveau 1) contre un joueur qui réfléchit deux coups, graine fixe
      var g = 12345, alea = function () { g = (g * 1103515245 + 12345) & 0x7fffffff; return g / 0x7fffffff; };
      var s = D.position(defi), n = 0, st = '';
      while (!(st = E.statut(s)) && n < 300) { s = E.jouer(s, E.choisir(s, s.tour === 'w' ? 3 : 1, alea)); n++; }
      dire(st === 'mat' && s.tour === 'b', titre + ' : partie simulée finie en ' + n + ' demi-coups : ' + (st || 'pas finie') + (st === 'mat' ? ' (les ' + (s.tour === 'b' ? 'blancs' : 'noirs') + ' gagnent)' : ''));
      // la réflexion par tranches choisit le même coup que la réflexion d'un trait
      var memes = true, p = E.depuisFEN('r1bq1rk1/pp2bppp/2n1pn2/2pp4/3P1B2/2PBPN2/PP1N1PPP/R2QK2R w KQ - 0 8');
      [1, 2, 3].forEach(function (niv) {
        var g1 = 7, g2 = 7, a1 = function () { g1 = (g1 * 1103515245 + 12345) & 0x7fffffff; return g1 / 0x7fffffff; }, a2 = function () { g2 = (g2 * 1103515245 + 12345) & 0x7fffffff; return g2 / 0x7fffffff; };
        var d = E.choisir(p, niv, a1), r = E.penser(p, niv, a2), tranches = 0; while (!r.avancer(1) && tranches++ < 10000);
        if (!r.coup || r.coup.de !== d.de || r.coup.a !== d.a) memes = false;
      });
      dire(memes, titre + ' : réfléchir par tranches donne le même coup que réfléchir d’un trait (niveaux 1, 2, 3)');
      return;
    }
    manches.forEach(function (m, k) {
      var plateaux = m.fen ? [null] : D.variantes(m);
      dire(plateaux.length >= 1, titre + (defi.manches ? ' manche ' + (k + 1) : '') + ' : ' + plateaux.length + ' départ(s)' + (m.fen ? ' (position réelle, jamais retournée)' : ', chacun aussi retourné gauche-droite'));
      plateaux.forEach(function (_, v) {
        (m.fen ? [0] : [0, 1]).forEach(function (retourne) {
          var t = titre + (defi.manches ? ' manche ' + (k + 1) : '') + (plateaux.length > 1 ? ' départ ' + (v + 1) : '') + (retourne ? ' retourné' : ''), s = D.position(defi, k, v, retourne);
          var taille = s.w + 'x' + s.h;
          if (!m.fen) dire(s.w === s.h && s.sq.length === s.w * s.w && (m.plateaux || [m.plateau])[v].every(function (l) { return l.length === s.w; }), t + ' : plateau carré ' + taille);
          if (age === 4) dire(s.w >= 4 && s.w <= 6, t + ' : petit plateau ' + taille);
          if (defi.type === 'solo') {
            var sol = D.resoudre(defi, s, s.etoiles);
            var ok = !!sol && (!defi.max || sol.length <= defi.max);
            dire(ok, t + ' ' + taille + ' : ' + (sol ? 'résolu en ' + sol.length + ' coups' + (defi.max ? ' (limite ' + defi.max + ')' : '') + ' : ' + sol.map(function (c) { return coup(s, c); }).join(' ') : 'PAS DE SOLUTION'));
            if (age === 4) dire(!!sol && sol.length <= 10, t + ' : à 4 ans, dix coups au plus');
            // le solveur par tranches trouve un chemin aussi court
            var r = D.chercheur(defi, s, s.etoiles), tr = 0; while (!r.avancer(1) && tr++ < 100000);
            dire(!!r.chemin && !!sol && r.chemin.length === sol.length, t + ' : l’indice (recherche par tranches) trouve un chemin aussi court');
            // les nombres écrits dans la consigne sont ceux du plateau
            var txt = D.texte(defi, s) + ' ' + (defi.dit || ''), nb = (txt.match(/les (\d+|trois|deux) (étoiles|pions)/) || [])[1];
            if (nb) { nb = nb === 'trois' ? 3 : nb === 'deux' ? 2 : +nb; var vrai = defi.but === 'captures' ? s.sq.filter(function (p) { return p && p.c === 'b'; }).length : s.etoiles.length; dire(nb === vrai, t + ' : la consigne annonce ' + nb + ', le plateau en a ' + vrai); }
            var lim = (txt.match(/en (\d+) (coups|sauts)/) || [])[1];
            if (lim) dire(+lim === defi.max, t + ' : la consigne annonce ' + lim + ' coups, la limite est ' + defi.max);
            // les blancs jouent seuls : jamais un roi blanc face à des pièces noires (sinon il faudrait les règles de l'échec)
            dire(!(E.roi(s, 'w') >= 0 && s.sq.some(function (p) { return p && p.c === 'b'; })), t + ' : pas de roi blanc face à des pièces noires');
            if (defi.but === 'promotion') dire(s.sq.filter(function (p) { return p && p.c === 'w'; }).length === 1, t + ' : un seul pion blanc');
            if (defi.but === 'etoiles' && age === 4) dire(s.etoiles.every(function (e) { return !s.sq[e]; }) && s.etoiles.length >= 2, t + ' : ' + s.etoiles.length + ' étoiles');
            return;
          }
          if (defi.type === 'danger') {
            var d = D.enDanger(s), blanches = s.sq.filter(function (p) { return p && p.c === 'w'; }).length;
            dire(d.length >= 1 && d.length <= 2 && blanches - d.length >= 2, t + ' : ' + d.length + ' pièce(s) en danger sur ' + blanches + ' : ' + d.map(function (i) { return s.sq[i].t + nom(s, i); }).join(' '));
            return;
          }
          var tous = E.coups(s), bons = tous.filter(function (c) { return D.juger(defi.type, s, c).ok; });
          var liste = bons.map(function (c) { return coup(s, c); }).join(' ');
          if (defi.type !== 'gratuit') {
            var kw = E.roi(s, 'w'), kb = E.roi(s, 'b');
            dire(kw >= 0 && kb >= 0 && !E.enEchec(s, 'b'), t + ' : deux rois, et le roi noir n’est pas déjà en échec (position possible)');
            dire(s.sq.filter(function (p) { return p && p.t === 'K'; }).length === 2 && Math.max(Math.abs(kw % s.w - kb % s.w), Math.abs(Math.floor(kw / s.w) - Math.floor(kb / s.w))) > 1, t + ' : un seul roi par camp, et ils ne se touchent pas');
            dire(!s.sq.some(function (p, j) { return p && p.t === 'P' && (j < s.w || j >= s.sq.length - s.w); }), t + ' : aucun pion sur la première ni la dernière rangée');
          }
          if (defi.type === 'gratuit') {
            var prises = tous.filter(function (c) { return c.prise; });
            dire(bons.length === 1 && prises.length >= 3, t + ' : ' + prises.length + ' prises possibles, une seule gratuite : ' + liste);
          } else if (defi.type === 'echec') {
            dire(bons.length >= 1 && bons.length <= 2 && tous.length >= 8 && !E.enEchec(s, 'w'), t + ' : ' + bons.length + ' échec(s) sur ' + tous.length + ' coups : ' + liste);
            dire(bons.every(function (c) { var s2 = E.jouer(s, c); return !E.attaquee(s2, c.a, 'b'); }), t + ' : l’échec ne donne pas la pièce');
          } else if (defi.type === 'sortir') {
            var faux = 0; s.sq.forEach(function (p, j) { if (p && p.c === 'w') faux += E.pseudo(s, j).length; }); faux -= tous.length;
            var facons = {}; tous.forEach(function (c) { facons[D.juger('sortir', s, c).comment] = 1; });
            var attendu = ['fuite', 'capture', 'barrage'][k];
            dire(E.enEchec(s, 'w') && tous.length >= 1 && faux >= 1 && Object.keys(facons).join() === attendu, t + ' : roi blanc en échec, ' + tous.length + ' parade(s), toutes par ' + Object.keys(facons).join(', ') + ' (attendu : ' + attendu + '), ' + faux + ' coups interdits : ' + liste);
          } else if (defi.type === 'mat') {
            var echecs = tous.filter(function (c) { return E.enEchec(E.jouer(s, c), 'b'); });
            dire(bons.length >= 1 && bons.length <= 2 && echecs.length > bons.length - (k === 0 && i === 11 ? 1 : 0) && !E.enEchec(s, 'w'), t + ' ' + taille + ' : ' + bons.length + ' mat(s) parmi ' + echecs.length + ' échecs et ' + tous.length + ' coups : ' + liste);
            // chaque mat annoncé est un vrai mat : le roi noir est en échec et les noirs n'ont plus aucun coup
            dire(bons.every(function (c) { var s2 = E.jouer(s, c); return E.statut(s2) === 'mat' && s2.tour === 'b'; }), t + ' : après le coup, le moteur dit bien « mat »');
          }
        });
      });
    });
  });
});

console.log('\n=== le troisième royaume ===');
(function () {
  function coupsDe(s, l) { return l.map(function (c) { return E.coups(s, c[0]).filter(function (m) { return m.a === c[1]; })[0]; }); }
  function saine(s) { var kw = E.roi(s, 'w'), kb = E.roi(s, 'b'), n = { w: 0, b: 0, pw: 0, pb: 0, k: 0 }; s.sq.forEach(function (p, i) { if (!p) return; n[p.c]++; if (p.t === 'P') { n['p' + p.c]++; if (i < 8 || i > 55) n.k = 9; } if (p.t === 'K') n.k++; });
    return n.k === 2 && n.w <= 16 && n.b <= 16 && n.pw <= 8 && n.pb <= 8 && Math.max(Math.abs(kw % 8 - kb % 8), Math.abs((kw >> 3) - (kb >> 3))) > 1 && !E.enEchec(s, 'b'); }
  var i = 0, couverts = {}; D.etapes[9].forEach(function (e) { for (var k = e.de; k <= e.a; k++) couverts[k] = (couverts[k] || 0) + 1; });
  dire(D[9].every(function (d, k) { return couverts[k] === 1 && d.retiens.length > 20 && (d.texte || d.manches[0].texte).length > 20; }), D[9].length + ' défis, chacun dans une étape et une seule, avec sa consigne et sa phrase à retenir');
  D[9].forEach(function (d) {
    i++; var titre = 'défi ' + i + ' (' + d.titre + ')', rates = [];
    if (d.type === 'special') { d.manches.forEach(function (m, k) { m.positions.forEach(function (l) {
      var x = D.lire(l), s = E.depuisFEN(x.fen), c = coupsDe(s, x.coups), genre = i === 1 ? 'roque' : 'ep', tous = E.coups(s).filter(function (z) { return z[genre]; });
      var bon = saine(s) && !E.enEchec(s, 'w') && c.every(function (z) { return z && z[genre]; }); if (i === 1) bon = bon && (k === 0 ? c[0].roque === 'K' : k === 1 ? c[0].roque === 'Q' : tous.length === 1); else bon = bon && tous.length === c.length;
      if (!bon) rates.push(l); }); }); dire(!rates.length, titre + ' : positions possibles, le coup spécial est permis' + rates.join(' | ')); return; }
    if (d.type === 'finale') { var pire = 0, lent = 0, vue = function (p) { var c = E.cle(p); vues[c] = (vues[c] || 0) + 1; return vues[c] >= 3 ? 'répétition' : ''; }; for (var n = 0; n < 25; n++) {
      var s = E.depuisFEN(T.finale(d.pieces, Math.random)), vues = {}, coups = 0, st = ''; while (!st && coups < 50) { s = E.jouer(s, T.chasser(s, vues)); coups++; st = E.statut(s) || vue(s); if (!st) { s = E.jouer(s, T.fuir(s)); st = E.statut(s) || vue(s); } }
      if (st !== 'mat') rates.push(st || 'trop long'); pire = Math.max(pire, coups); lent += coups; } dire(!rates.length, titre + ' : en suivant les indices, mat à chaque fois (25 finales, ' + (lent / 25).toFixed(1) + ' coups en moyenne, ' + pire + ' au plus) ' + rates.join()); return; }
    if (!d.pool) return;
    var l = P[d.pool]; dire(l.length >= d.fois * 8 && new Set(l).size === l.length, titre + ' : ' + l.length + ' positions différentes');
    l.forEach(function (ligne) { [0, 1].forEach(function (r) {
      var x = D.lire(ligne); if (r) x = D.retourner(x); var s = E.depuisFEN(x.fen), m = coupsDe(s, x.coups)[0], tous = E.coups(s), mats = T.peutMater(s), bon = saine(s) && !E.enEchec(s, 'w') && !!m && x.coups.length === 1;
      if (bon && d.type === 'mat') bon = mats.length === 1 && mats[0].de === m.de && mats[0].a === m.a;
      else if (bon && d.type === 'mat2') bon = !mats.length && tous.every(function (c) { return T.mateEnDeux(s, c) === (c === m || c.de === m.de && c.a === m.a); });
      else if (bon) bon = r ? T.figure(s, m) === null === (d.theme === 'prise') && T.gain(s, m, 2) >= 2 : T.seulBon(d.theme, s, m);
      if (!bon) rates.push(ligne);
    }); });
    dire(!rates.length, titre + ' : chaque position a un seul bon coup, et c’est bien celui de la leçon ' + rates.slice(0, 3).join(' | '));
    var c = {}; for (n = 0; n < 200; n++) c[D.tirer(d)[0].fen] = 1; dire(Object.keys(c).length >= 12, titre + ' : ' + Object.keys(c).length + ' premières positions au tirage');
  });
  // la grande maîtresse est plus forte que le chevalier
  var points = 0; for (var g = 0; g < 4; g++) { var s = E.depuisFEN(E.DEPART), n = 0, st = '', elle = g % 2 ? 'b' : 'w'; while (!(st = E.statut(s)) && n++ < 160) { var r; if (s.tour === elle) { r = T.penser(s); r.avancer(0); } else { r = E.penser(s, 3); r.avancer(0); } s = E.jouer(s, r.coup); }
    points += st === 'mat' ? (s.tour === elle ? 0 : 1) : (T.bilan(s) * (s.tour === elle ? 1 : -1) > 2 ? 0.8 : 0.5); }
  dire(points > 2, 'la grande maîtresse contre le chevalier : ' + points + ' points sur 4 parties');
})();

// le moment « comprendre l'autre » (autre.html)
(function () {
  var l = require('../joueurs/outils/autre-verifier.js')(__dirname); dire(!l.length, 'le cadeau du cavalier' + (l.length ? ' : ' + l.join(' ; ') : ' : le moment est complet'));
  var s = E.creer(globalThis.Autre.POSITION, { tour: 'b' });
  function coup(x, de, a) { return E.coups(x).filter(function (m) { return m.de === de && m.a === a; })[0]; }
  function matEnUn(x) { return E.coups(x).filter(function (m) { var y = E.jouer(x, m); return !E.coups(y).length && E.enEchec(y, y.tour); }); }
  var prise = coup(s, 3, 27), porte = coup(s, 15, 23); dire(!!prise && !!porte && !E.enEchec(s, 'b'), 'prendre le cavalier, ouvrir la porte : deux coups permis');
  if (!prise || !porte) return;
  var m = matEnUn(E.jouer(s, prise)); dire(m.length === 1 && m[0].de === 60 && m[0].a === 4, 'prendre le cavalier : la tour blanche fait mat au fond, et c’est le seul mat');
  dire(!matEnUn(E.jouer(s, porte)).length, 'le pion avancé : plus aucun mat en un coup');
})();

console.log(erreurs ? '\n' + erreurs + ' PROBLÈME(S)' : '\nTout est bon.');
process.exit(erreurs ? 1 : 0);
