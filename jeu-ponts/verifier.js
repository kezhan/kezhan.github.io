// node verifier.js : rejoue la solution de chaque chantier avec la physique du jeu, et vérifie que les mauvaises
// réponses échouent bien (sinon le chantier n'apprend rien). Sort avec un code d'erreur au moindre écart.
// Le jeu entier, joué dans un vrai navigateur à cinq tailles d'écran : node outils/jouer.js
'use strict';
var P = require('./physique.js'), C = require('./grands.js');
var erreurs = 0;
function dire(ok, texte) { if (!ok) erreurs++; console.log((ok ? '  ok  ' : ' RATÉ ') + texte); }
function permutations(n) {
  if (n === 1) return [[0]];
  var r = []; permutations(n - 1).forEach(function (p) { for (var i = 0; i <= p.length; i++) { var q = p.slice(); q.splice(i, 0, n - 1); r.push(q); } });
  return r;
}
function sousEnsembles(n) { var r = []; for (var m = 1; m < (1 << n); m++) { var s = []; for (var i = 0; i < n; i++) if (m & (1 << i)) s.push(i); r.push(s); } return r; }
function pile(niv, ordre) {
  var base = { x: 600, l: niv.baseL };
  return { base: base, blocs: ordre.map(function (i) { return { x: 600, l: niv.blocs[i].l, h: niv.blocs[i].h }; }) };
}

[4, 7, 9].forEach(function (age) {
  console.log('\n=== série ' + age + ' ===');
  C[age].concat(age === 9 ? [] : [C.libre[age]]).forEach(function (niv, i) {
    var nom = (i < C[age].length ? 'chantier ' + (i + 1) : 'chantier libre') + ' (' + niv.type + ')';
    if (niv.type === 'planche') {
      var bonnes = niv.choix.filter(function (l) { return P.jugerPlanche(niv, l) === 'bonne'; });
      var ecart = Math.min.apply(null, niv.choix.map(function (l) { return l === bonnes[0] ? 999 : Math.abs(l - bonnes[0]); }));
      dire(bonnes.length === 1 && ecart >= 40, nom + ' : une seule bonne planche (' + bonnes.join(',') + '), écart mini ' + ecart + ' ; ' +
        niv.choix.map(function (l) { return l + '=' + P.jugerPlanche(niv, l); }).join(' '));
    } else if (niv.type === 'bascule') {
      var g = niv.gauche.reduce(function (s, a) { return s + C.POIDS[a]; }, 0);
      var gagnants = sousEnsembles(niv.choix.length).filter(function (s) { return s.reduce(function (t, k) { return t + C.POIDS[niv.choix[k]]; }, 0) === g; });
      var sol = niv.solution.reduce(function (t, k) { return t + C.POIDS[niv.choix[k]]; }, 0);
      var B = P.creerBalance(0.3, -0.3), ch = [{ d: -1, p: g }, { d: 1, p: sol }];
      for (var k = 0; k < 600; k++) B.pas(1 / 60, ch);
      dire(sol === g && Math.abs(B.angle) < 0.004 && gagnants.length < (1 << niv.choix.length) - 1, nom + ' : la solution équilibre (angle final ' + B.angle.toFixed(4) + '), ' + gagnants.length + ' combinaison(s) gagnante(s) sur ' + ((1 << niv.choix.length) - 1));
      var B2 = P.creerBalance(0.3, -0.3); for (k = 0; k < 600; k++) B2.pas(1 / 60, [{ d: -1, p: g }, { d: 1, p: g + 1 }]);
      dire(Math.abs(B2.angle) > 0.29, nom + ' : un de trop et la bascule penche (angle ' + B2.angle.toFixed(2) + ')');
    } else if (niv.type === 'pile' && !niv.libre) {
      var p = pile(niv, niv.ordre), h = P.hauteurPile(p.blocs);
      dire(h === niv.cible && !P.jugerPile(p.base, p.blocs) && !P.jugerTraversee(p.base, p.blocs), nom + ' : la solution atteint ' + h + '/' + niv.cible + ' et tient sous l’animal');
      var tous = permutations(niv.blocs.length), tiennent = tous.filter(function (o) { var q = pile(niv, o); return !P.jugerPile(q.base, q.blocs) && !P.jugerTraversee(q.base, q.blocs); });
      var memes = niv.blocs.every(function (b) { return b.l === niv.blocs[0].l; });
      dire(memes || tiennent.length < tous.length, nom + ' : ' + tiennent.length + ' ordre(s) sur ' + tous.length + ' tiennent' + (memes ? ' (blocs identiques)' : ''));
      var decale = pile(niv, niv.ordre); var sous = decale.blocs.length > 1 ? decale.blocs[decale.blocs.length - 2] : decale.base; decale.blocs[decale.blocs.length - 1].x += sous.l / 2 + 6;
      dire(!!P.jugerPile(decale.base, decale.blocs), nom + ' : un bloc posé trop de travers tombe');
    } else if (niv.type === 'pile') {
      var o = niv.blocs.map(function (b, k) { return k; }), q = pile(niv, o);
      dire(!P.jugerPile(q.base, q.blocs), nom + ' : la tour complète, bien centrée, tient (hauteur ' + P.hauteurPile(q.blocs) + ')');
    } else if (niv.type === 'balance') {
      var charges = niv.posees.concat(niv.poids.map(function (pp, k) { return { d: niv.solution[k], p: pp }; }));
      var nb = 0, total = Math.pow(niv.bras, niv.poids.length);
      for (var c = 0; c < total; c++) { var ch2 = niv.posees.slice(), x = c; niv.poids.forEach(function (pp) { ch2.push({ d: 1 + x % niv.bras, p: pp }); x = Math.floor(x / niv.bras); }); if (P.equilibre(ch2)) nb++; }
      var Bb = P.creerBalance(0.3, 0); for (var kk = 0; kk < 600; kk++) Bb.pas(1 / 60, charges);
      dire(P.equilibre(charges) && Math.abs(Bb.angle) < 0.004 && nb < total, nom + ' : la solution équilibre, ' + nb + ' placement(s) gagnant(s) sur ' + total);
      if (niv.mystere) {      // le poids mystère se calcule : une seule réponse possible, et elle est proposée une fois
        var droite = charges.reduce(function (s, q) { return s + (q.d > 0 ? q.d * q.p : 0); }, 0), justes = niv.choix.filter(function (v) { return niv.posees.reduce(function (s, q) { return s + (q.d < 0 ? -q.d * (q.m ? v : q.p) : 0); }, 0) === droite; });
        dire(justes.length === 1 && justes[0] === niv.mystere && niv.posees.every(function (q) { return !q.m || q.p === niv.mystere; }), nom + ' : le poids mystère pèse ' + justes.join(',') + ' parmi ' + niv.choix.join(' '));
      }
    } else if (niv.type === 'pont') {
      var valides = niv.solution.every(function (pt) { return P.poutreValide(niv, pt); });
      if (niv.libre) {
        var r0 = P.simuler(niv, [], [P.vehiculeLibre(0)]), n = 0;
        while (n < 30 && P.simuler(niv, niv.solution, [P.vehiculeLibre(n)]).reussi) n++;
        dire(valides && !r0.reussi && n >= 4 && n < 30 && niv.solution.length <= niv.budget, nom + ' : tablier nu = ' + (r0.reussi ? 'passe' : 'tombe') + ' ; le pont modèle laisse passer ' + n + ' véhicules puis casse (' + niv.solution.length + '/' + niv.budget + ' poutres)');
        return;
      }
      var r = P.simuler(niv, niv.solution);
      dire(valides && r.reussi && P.permis(niv, niv.solution), nom + ' : solution ' + (r.reussi ? 'passe' : 'ÉCHOUE (' + r.cause + ', ' + r.passes + ' passés)') + ', ' + niv.solution.length + '/' + niv.budget + ' poutres, effort max ' + Math.round(r.effortMax * 100) + ' %, ' + r.duree.toFixed(1) + ' s');
      var nu = P.simuler(niv, []);
      dire(!nu.reussi, nom + ' : sans rien ajouter, ' + (nu.reussi ? 'ça passe (trop facile)' : 'ça tombe (' + nu.cause + ', effort ' + Math.round(nu.effortMax * 100) + ' %)'));
      if (niv.pieces) dire(niv.consigne.indexOf(niv.pieces + ' pièces') >= 0, nom + ' : la solution coûte ' + P.cout(niv.solution) + ' pièces sur ' + niv.pieces);
      if (niv.cables) {
        var envers = niv.solution.map(function (p) { return niv.budget ? p.slice(0, 4).concat([1]) : [p[0], -p[1], p[2], -p[3], 1]; });
        dire(!P.simuler(niv, envers).reussi, nom + (niv.budget ? ' : tout en câbles' : ' : les câbles attachés en dessous') + ', ça tombe');
      }
      if (niv.demande) {
        var dem = P.poutreDemandee(r.essai, niv.demande);
        dire(dem && dem.pointe > 0 === (niv.demande === 'tire') && dem.effortMax > 0.3, nom + ' : la question porte sur ' + dem.ref.join(',') + ', ' + (dem.pointe > 0 ? 'tirée' : 'poussée') + ' à ' + Math.round(dem.effortMax * 100) + ' %');
      }
      if (niv.solution.length > 1) {
        var pires = niv.solution.map(function (_, k) { return P.simuler(niv, niv.solution.filter(function (_, j) { return j !== k; })).reussi; });
        console.log('        une poutre en moins : ' + pires.map(function (v) { return v ? 'passe' : 'tombe'; }).join(' '));
      }
    }
  });
});
C[9].forEach(function (n, i) { dire(n.consigne.length <= 100 && n.lecon.length <= 125, 'série 9, chantier ' + (i + 1) + ' : consigne ' + n.consigne.length + ', leçon ' + n.lecon.length + ' signes'); });
// à 4 ans on ne lit pas : la phrase dite nomme le geste, et reste courte
C[4].concat([C.libre[4]]).forEach(function (n, i) { dire(/[Tt]ouche/.test(n.dire) && n.dire.length <= 80, '4 ans, chantier ' + (i + 1) + ' : « ' + n.dire + ' »'); });
console.log(erreurs ? '\n' + erreurs + ' écart(s).' : '\nTous les chantiers sont réussissables.');
process.exit(erreurs ? 1 : 0);
