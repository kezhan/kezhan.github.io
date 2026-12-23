// node verifier.js : teste le moteur (nombres de coups connus) puis vérifie que chaque défi est résoluble, et que les
// mauvaises réponses existent bien (sinon le défi n'apprend rien). Sort avec un code d'erreur au moindre écart.
'use strict';
var E = require('./moteur.js'), D = require('./defis.js');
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
    if (defi.type === 'trouve') {
      dire(manches.every(function (m) { return m.choix.filter(function (c) { return c === m.cible; }).length === 1; }), titre + ' : ' + manches.length + ' manches, la pièce cherchée est là une seule fois');
      return;
    }
    if (defi.type === 'partie') {
      // une partie entière : l'adversaire du jeu (niveau 1) contre un joueur qui réfléchit deux coups, graine fixe
      var g = 12345, alea = function () { g = (g * 1103515245 + 12345) & 0x7fffffff; return g / 0x7fffffff; };
      var s = D.position(defi), n = 0, st = '';
      while (!(st = E.statut(s)) && n < 300) { s = E.jouer(s, E.choisir(s, s.tour === 'w' ? 3 : 1, alea)); n++; }
      dire(st === 'mat' && s.tour === 'b', titre + ' : partie simulée finie en ' + n + ' demi-coups : ' + (st || 'pas finie') + (st === 'mat' ? ' (les ' + (s.tour === 'b' ? 'blancs' : 'noirs') + ' gagnent)' : ''));
      return;
    }
    manches.forEach(function (m, k) {
      var t = titre + (defi.manches ? ' manche ' + (k + 1) : ''), s = D.position(defi, k);
      var taille = s.w + 'x' + s.h;
      if (age === 4) dire(s.w === s.h && s.w >= 4 && s.w <= 6, t + ' : plateau ' + taille);
      if (defi.type === 'solo') {
        var sol = D.resoudre(defi, s, s.etoiles);
        var ok = !!sol && (!defi.max || sol.length <= defi.max);
        dire(ok, t + ' ' + taille + ' : ' + (sol ? 'résolu en ' + sol.length + ' coups' + (defi.max ? ' (limite ' + defi.max + ')' : '') + ' : ' + sol.map(function (c, j) { var r = coup(j ? null || s : s, c); return r; }).join(' ') : 'PAS DE SOLUTION'));
        if (defi.but === 'promotion') {
          // il doit exister un piège (pion bloqué) seulement au second défi ; sinon tant mieux
          dire(s.sq.filter(function (p) { return p && p.c === 'w'; }).length === 1, t + ' : un seul pion blanc');
        }
        return;
      }
      if (defi.type === 'danger') {
        var d = D.enDanger(s), blanches = s.sq.filter(function (p) { return p && p.c === 'w'; }).length;
        dire(d.length >= 1 && d.length < blanches, t + ' : ' + d.length + ' pièce(s) en danger sur ' + blanches + ' : ' + d.map(function (i) { return s.sq[i].t + nom(s, i); }).join(' '));
        return;
      }
      var tous = E.coups(s), bons = tous.filter(function (c) { return D.juger(defi.type, s, c).ok; });
      var liste = bons.map(function (c) { return coup(s, c); }).join(' ');
      if (defi.type !== 'gratuit') dire(E.roi(s, 'w') >= 0 && E.roi(s, 'b') >= 0 && !E.enEchec(s, 'b'), t + ' : deux rois, et le roi noir n’est pas déjà en échec');
      if (defi.type === 'gratuit') {
        var prises = tous.filter(function (c) { return c.prise; });
        dire(bons.length === 1 && prises.length >= 3, t + ' : ' + prises.length + ' prises possibles, une seule gratuite : ' + liste);
      } else if (defi.type === 'echec') {
        dire(bons.length >= 1 && bons.length < tous.length && !E.enEchec(s, 'w'), t + ' : ' + bons.length + ' échec(s) sur ' + tous.length + ' coups : ' + liste);
      } else if (defi.type === 'sortir') {
        var faux = 0; s.sq.forEach(function (p, i) { if (p && p.c === 'w') faux += E.pseudo(s, i).length; }); faux -= tous.length;
        var facons = {}; tous.forEach(function (c) { facons[D.juger('sortir', s, c).comment] = 1; });
        dire(E.enEchec(s, 'w') && tous.length >= 1 && faux >= 1, t + ' : roi blanc en échec, ' + tous.length + ' parade(s) (' + Object.keys(facons).join(', ') + '), ' + faux + ' coups interdits : ' + liste);
      } else if (defi.type === 'mat') {
        var echecs = tous.filter(function (c) { return E.enEchec(E.jouer(s, c), 'b'); });
        dire(bons.length >= 1 && bons.length <= 2 && !E.enEchec(s, 'w'), t + ' ' + taille + ' : ' + bons.length + ' mat(s) parmi ' + echecs.length + ' échecs et ' + tous.length + ' coups : ' + liste);
      }
    });
  });
});

console.log(erreurs ? '\n' + erreurs + ' PROBLÈME(S)' : '\nTout est bon.');
process.exit(erreurs ? 1 : 0);
