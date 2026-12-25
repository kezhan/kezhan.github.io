// node verifier.js : teste le moteur (nombres de coups connus) puis vérifie que chaque défi est résoluble, et que les
// mauvaises réponses existent bien (sinon le défi n'apprend rien). Sort avec un code d'erreur au moindre écart.
'use strict';
var E = require('./moteur.js'), D = require('./grands.js'), C = require('./calcul.js');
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

[3, 4, 7].forEach(function (age) {
  console.log('\n=== ' + age + ' ans : ' + D[age].length + ' défis ===');
  dire(D[age].length >= (age === 3 ? 6 : 10), D[age].length + ' défis');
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
          if (age < 7) dire(s.w >= (age === 3 ? 3 : 4) && s.w <= (age === 3 ? 3 : 6), t + ' : petit plateau ' + taille);
          if (defi.type === 'solo') {
            var sol = D.resoudre(defi, s, s.etoiles);
            var ok = !!sol && (!defi.max || sol.length <= defi.max);
            dire(ok, t + ' ' + taille + ' : ' + (sol ? 'résolu en ' + sol.length + ' coups' + (defi.max ? ' (limite ' + defi.max + ')' : '') + ' : ' + sol.map(function (c) { return coup(s, c); }).join(' ') : 'PAS DE SOLUTION'));
            if (age < 7) dire(!!sol && sol.length <= (age === 3 ? 2 : 10), t + ' : ' + (age === 3 ? 'deux coups' : 'dix coups') + ' au plus');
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
            if (defi.but === 'etoiles' && age < 7) dire(s.etoiles.every(function (e) { return !s.sq[e]; }) && s.etoiles.length >= (age === 3 ? 1 : 2), t + ' : ' + s.etoiles.length + ' étoiles');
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

// ---------- les grands défis (9 à 12 ans) : chaque réponse est recalculée ici sans passer par calcul.js ----------
console.log('\n=== 9 à 12 ans : ' + D[9].length + ' défis ===');
(function () {
  var VAL = { P: 1, N: 3, B: 3, R: 5, Q: 9, K: 0 };
  function total(s) { return s.sq.reduce(function (t, p) { return p && p.c !== 'x' ? t + (p.c === 'w' ? 1 : -1) * VAL[p.t] : t; }, 0); }
  // minimax tout simple, sans raccourci : n coups libres, puis les prises seulement (le joueur peut s'arrêter de prendre) ; vu des blancs
  function mm(s, n, fond) {
    var m = E.coups(s), b = s.tour === 'w', echec = E.enEchec(s, s.tour), v, r;
    if (!m.length) return echec ? (b ? -1000 : 1000) : 0;
    if (fond > 12) return total(s);
    if (n <= 0 && !echec) { r = total(s); m = m.filter(function (c) { return c.prise || c.promo; }); } else r = b ? -1e6 : 1e6;
    m.forEach(function (c) { v = mm(E.jouer(s, c), n - 1, fond + 1); r = b ? Math.max(r, v) : Math.min(r, v); });
    return r;
  }
  function classe(s, n) { var t = total(s); return E.coups(s).map(function (c) { return { c: c, g: mm(E.jouer(s, c), n, 0) - t }; }).sort(function (a, b) { return b.g - a.g; }); }
  function meme(a, b) { return a && b && a.de === b.de && a.a === b.a && (a.promo || '') === (b.promo || ''); }
  function sain(s) { var w = E.roi(s, 'w'), b = E.roi(s, 'b'); return w >= 0 && b >= 0 && s.sq.filter(function (p) { return p && p.t === 'K'; }).length === 2 && !E.enEchec(s, E.autre(s.tour)) && !s.sq.some(function (p, j) { return p && p.t === 'P' && (j < s.w || j >= s.sq.length - s.w); }); }
  function phrase(t) { return typeof t === 'string' && t.length > 15 && !/undefined|\bnull\b|NaN|\{|  |(^| )(le le|la la) /.test(t) && /[.!?]$/.test(t) && !/ [,.]/.test(t); }
  function aides(d, s, m, etape) {   // une explication, bien écrite, pour chaque mauvais coup
    return E.coups(s).filter(function (c) { return !D.estBon(d, s, c, m, etape); }).every(function (c) { var x = D.pourquoi(d, s, c, m, etape); return phrase(x.texte) && (x.fleches || []).every(function (f) { return f[0] >= 0 && f[1] >= 0; }) || (console.log(x.texte), false); });
  }
  var couverts = {}; D.etapes[9].forEach(function (e) { for (var i = e.de; i <= e.a; i++) couverts[i] = (couverts[i] || 0) + 1; });
  dire(D[9].every(function (_, i) { return couverts[i] === 1; }), 'chaque défi est dans une étape et une seule');
  [3, 4, 7, 9].forEach(function (a) { dire(D.ages[a].length === D[a].length && D.ages[a].every(function (x, i, t) { return !i || x >= t[i - 1]; }), 'table des âges ' + a + ' : un âge par défi, qui monte'); });
  D[9].forEach(function (d, i) {
    var titre = 'défi ' + (i + 1) + ' (' + d.type + (d.motif ? ' ' + d.motif : d.but ? ' ' + d.but : '') + ')';
    dire(phrase(d.retiens) && (d.type === 'partie' || phrase(D.motConseil(d))), titre + ' : une phrase à retenir et un conseil');
    var n, t, bon = true, vus = {};
    if (d.type === 'case') {
      for (n = 0; n < 500; n++) { t = D.tirer(d); if (t.length !== 4) bon = false; t.forEach(function (m) { var s = D.depuis(d, m), nom = 'abcdefgh'[m.cible % 8] + (8 - Math.floor(m.cible / 8)); vus[nom] = 1; if (D.texte(d, s, m).indexOf('case ' + nom + '.') < 0) bon = false; for (var j = 0; j < 64; j++) if (j !== m.cible && !phrase(D.pourquoiCase(s, j, m.cible))) bon = false; }); }
      dire(bon && Object.keys(vus).length > 50, titre + ' : 2000 cases tirées, ' + Object.keys(vus).length + ' différentes, bien nommées'); return;
    }
    if (d.type === 'coup') {
      for (n = 0; n < 400; n++) { t = D.tirer(d); t.forEach(function (m, k) {
        var s = D.depuis(d, m), L = { R: 'K', D: 'Q', T: 'R', F: 'B', C: 'N' }, l = m.ecrit.match(/^([RDTFC]?)([a-h]?)(x?)([a-h])([1-8])$/); vus[m.ecrit] = 1;
        if (!l) { bon = false; return; }
        var a = (8 - +l[5]) * 8 + 'abcdefgh'.indexOf(l[4]), qui = E.coups(s).filter(function (c) { return c.a === a && c.t === (L[l[1]] || 'P') && !!c.prise === !!l[3] && (!l[2] || 'abcdefgh'[c.de % 8] === l[2]); });
        if (qui.length !== 1 || !D.estBon(d, s, qui[0], m, 0) || (l[2] && !(l[3] && !l[1]))) bon = false;
        if (n < 25 && !aides(d, s, m, 0)) bon = false;
      }); }
      dire(bon && Object.keys(vus).length > 30, titre + ' : 1600 coups écrits, ' + Object.keys(vus).length + ' différents, un seul coup permis pour chacun'); return;
    }
    if (d.type === 'course') {
      var oui = 0, tot = 0, regle = true;
      var W = 8, memo = {};
      var gagne = function (s) {   // recherche complète avec les règles du moteur
        var k = E.cle(s); if (memo[k] !== undefined) return memo[k];
        var m = E.coups(s), r;
        if (s.tour === 'w') r = m.some(function (c) { return c.promo ? !E.coups(E.jouer(s, c)).some(function (x) { return x.prise; }) : gagne(E.jouer(s, c)); });
        else r = m.every(function (c) { return !c.prise && gagne(E.jouer(s, c)); });
        return memo[k] = r;
      };
      for (n = 0; n < 150; n++) { t = D.tirer(d); t.forEach(function (m) { var s = D.depuis(d, m), v = gagne(s), c = D.carre(s); tot++; if (v) oui++; vus[m.plateau.join('/') + m.tour] = 1; if (D.bonneReponse(d, s) !== v) bon = false; if (c.dedans === v) regle = false; if (E.attaquee(s, E.roi(s, 'b'), 'w') || c.x < 0 || c.x + c.l > W) bon = false; }); }
      dire(bon && regle && oui * 2 === tot, titre + ' : ' + tot + ' courses (' + Object.keys(vus).length + ' différentes), la réponse et la règle du carré confirmées par une recherche complète'); return;
    }
    if (d.type === 'partie') return;
    dire(d.manches.length >= 2 && d.manches.every(function (m) { return m.plateaux.length >= 2; }), titre + ' : ' + d.manches.length + ' manches, plusieurs départs chacune');
    d.manches.forEach(function (m, k) { m.plateaux.forEach(function (_, v) { [0, 1].forEach(function (r) {
      var p = D.variantes(m)[v], s, t = titre + ' ' + (k + 1) + '.' + (v + 1) + (r ? ' retourné' : ''), l, c, x, s2, s3, rep, cle;
      if (r) p = D.miroir(p); s = D.depuis(d, { plateau: p }); m = { plateaux: m.plateaux, plateau: p };
      cle = p.join('/'); if (vus[cle]) dire(false, t + ' : plateau déjà vu'); vus[cle] = 1;
      dire(sain(s) && s.w === 6 && s.h === 6 && (d.type === 'verdict' || !E.enEchec(s, 'w')), t + ' : position possible');
      if (d.type === 'verdict') {
        x = E.statut(s); x = x === 'mat' || x === 'pat' ? x : 'echec';
        dire(D.bonneReponse(d, s) === x && E.enEchec(s, 'b') === (x !== 'pat') && ['echec', 'mat', 'pat'].every(function (y) { return y === x || phrase(D.pourquoiReponse(d, s, y)); }) && phrase(D.finReponse(d, s)), t + ' : ' + x); return;
      }
      if (d.type === 'cloue') {
        var sb = E.creer(p, { tour: 'b' });
        l = []; s.sq.forEach(function (q, j) { if (q && q.c === 'b' && q.t !== 'K' && E.pseudo(sb, j).length && !E.coups(sb, j).length) l.push(j); });
        dire(l.length === 1 && C.clouees(s, 'b')[0].i === l[0] && s.sq.every(function (q, j) { return j === l[0] || !q || q.c !== 'b' || E.coups(sb, j).length > 0; }) && s.sq.every(function (q, j) { return j === l[0] || !q || phrase(D.pourquoiCloue(s, j).texte); }), t + ' : une seule pièce noire ne peut pas bouger, ' + s.sq[l[0]].t + nom(s, l[0])); return;
      }
      if (d.type === 'echange') {
        l = classe(s, 0); c = D.bonCoup(d, s, m, 0);
        dire(meme(l[0].c, c) && c.prise && l[0].g >= 2 && l[1].g <= l[0].g - 2 && l.filter(function (y) { return y.c.prise; }).length >= 3, t + ' : ' + coup(s, c) + ' rapporte ' + l[0].g + ', le suivant ' + l[1].g);
        dire(aides(d, s, m, 0), t + ' : chaque mauvais coup est expliqué'); return;
      }
      if (d.type === 'piege') {
        l = classe(s, 2); c = D.bonCoup(d, s, m, 0); s2 = E.jouer(s, c); rep = C.reponse(s2, 1); s3 = E.jouer(s2, rep); x = classe(s3, 0);
        dire(meme(l[0].c, c) && l[0].g >= 3 && l[1].g <= l[0].g - 2, t + ' : ' + coup(s, c) + ' gagne ' + l[0].g + ', le suivant ' + l[1].g);
        dire(meme(x[0].c, D.bonCoup(d, s3, m, 1)) && x[0].c.prise && (!x[1] || x[1].g < x[0].g) && total(s3) + x[0].g - total(s) >= 2, t + ' : après ' + coup(s2, rep) + ', une seule récolte : ' + coup(s3, x[0].c));
        // le motif annoncé est bien là
        var kb = E.roi(s2, 'b'), vis = E.pseudo(s2, c.a, true).map(function (y) { return y.a; }).filter(function (j) { return s2.sq[j] && s2.sq[j].c === 'b'; }), motif;
        if (d.motif === 'fourchette') motif = vis.length >= 2 && (i !== 4 || s2.sq[c.a].t === 'N');
        if (d.motif === 'clouage') { x = C.clouees(s2, 'b'); motif = x.length === 1 && x[0].par === c.a && VAL[s2.sq[x[0].i].t] > VAL[c.t] && !E.enEchec(s2, 'b'); }
        if (d.motif === 'decouverte') motif = E.attaquants(s2, kb, 'w').length === 1 && E.attaquants(s2, kb, 'w')[0] !== c.a && vis.some(function (j) { return 'QR'.indexOf(s2.sq[j].t) >= 0; });
        dire(motif && phrase(D.bravoPiege(d, s, c).texte) && aides(d, s, m, 0) && aides(d, s3, m, 1), t + ' : ' + D.bravoPiege(d, s, c).texte); return;
      }
      if (d.type === 'mat2') {
        l = E.coups(s).filter(function (y) { var z = E.jouer(s, y), q = E.coups(z); return q.length ? q.every(function (w) { var a = E.jouer(z, w); return E.coups(a).some(function (b) { return E.statut(E.jouer(a, b)) === 'mat'; }); }) : E.enEchec(z, 'b'); });
        s2 = E.jouer(s, l[0]);
        dire(l.length === 1 && meme(l[0], D.bonCoup(d, s, m, 0)) && E.coups(s2).length > 0 && aides(d, s, m, 0) && E.coups(s2).every(function (w) { return aides(d, E.jouer(s2, w), m, 1); }), t + ' : ' + coup(s, l[0]) + ', ' + E.coups(s2).length + ' réponse(s), mat à chaque fois'); return;
      }
      // finales : on rejoue la partie entière contre la meilleure défense
      l = E.coups(s).filter(function (y) { return D.estBon(d, s, y, m, 0); }); var lim = D.limite(s), z = s, nb = 0, ok = true;
      dire(d.but === 'mat' ? l.length < E.coups(s).length : l.length === 1, t + ' : ' + l.length + ' bon(s) coup(s) sur ' + E.coups(s).length);
      while (nb < 30) { ok = ok && aides(d, z, m, 0); c = D.bonCoup(d, z, m, 0); z = E.jouer(z, c); nb++; if (c.promo || E.statut(z) === 'mat') break; z = E.jouer(z, C.defend(z)); }
      dire(ok && nb <= lim, t + ' : ' + (d.but === 'mat' ? 'mat' : 'promotion') + ' en ' + nb + ' coups (limite ' + lim + '), chaque faute expliquée');
    }); }); });
  });
  // la table des finales, comparée au moteur coup par coup sur des positions au hasard
  var g = 9, faux = 0, essais = 0; function al(k) { g = (g + 0x6D2B79F5) | 0; var t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) % k; }
  while (essais < 8000) {
    var T = 'QP'[al(2)], k = al(36), q = T === 'P' ? 6 + al(24) : al(36), b = al(36), l = '.'.repeat(36).split(''); if (k === q || q === b || k === b) continue;
    l[k] = 'K'; l[q] = T; l[b] = 'k'; var s = E.creer([0, 6, 12, 18, 24, 30].map(function (y) { return l.slice(y, y + 6).join(''); }), { tour: al(2) ? 'w' : 'b' });
    if (Math.max(Math.abs(k % 6 - b % 6), Math.abs(Math.floor(k / 6) - Math.floor(b / 6))) < 2 || E.enEchec(s, E.autre(s.tour))) continue;
    essais++; var ms = E.coups(s).filter(function (c) { return !c.promo || c.promo === 'Q'; }), vs = ms.map(function (c) { var z = E.jouer(s, c); return c.promo ? (C.distance(z) || E.statut(z) === 'mat' ? 1 : 0) : C.distance(z); }), d = C.distance(s), a;
    if (!ms.length) a = E.enEchec(s, s.tour) ? 1 : 0; else if (s.tour === 'w') { vs = vs.filter(Boolean); a = vs.length ? Math.min.apply(null, vs) + 1 : 0; } else a = vs.every(Boolean) ? Math.max.apply(null, vs) + 1 : 0;
    if (T === 'P' ? !!a !== !!d : a !== d) faux++;
  }
  dire(!faux, 'table des finales : ' + essais + ' positions comparées au moteur, ' + faux + ' écart(s)');
})();

console.log(erreurs ? '\n' + erreurs + ' PROBLÈME(S)' : '\nTout est bon.');
process.exit(erreurs ? 1 : 0);
