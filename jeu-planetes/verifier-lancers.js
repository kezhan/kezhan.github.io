// Vérifie que tous les lancers de « Mission planètes » sont réussissables, avec de la marge pour un enfant.
//   node jeu-planetes/verifier-lancers.js      (code de sortie 0 si tout est bon)
// Pour chaque lancer à viser : on essaie tous les angles (pas de 1°) et toutes les forces (pas de 2 %),
// et on cherche le plus grand carré de réglages qui réussissent tous. Il faut au moins ±4° et ±8 % de force.
// On vérifie aussi que viser tout droit vers la cible échoue (il faut compter avec la gravité), que le lancer
// « aide » montré en dernier recours réussit, et pour les 4 ans que les trois poussées font bien ce qui est dit.
'use strict';
var P = require('./physique.js'), N = P.NIVEAUX, ok = true;
function dit(bon, txt) { console.log((bon ? '  ✓ ' : '  ✗ ') + txt); if (!bon) ok = false; }
function fin(niv, a, f) { return P.lancer(niv, a, f).fin; }

['lune', 'saturne', 'uranus', 'neptune', 'retour'].forEach(function (nom) {
  var niv = N[nom], g = [], a, f, i, j, n = 0;
  console.log('Lancer « ' + nom + ' »');
  for (a = -90; a <= 120; a++) { var l = []; for (j = 0; j <= 50; j++) { var r = fin(niv, a, j / 50) === 'cible' ? 1 : 0; n += r; l.push(r); } g.push(l); }
  var best = { k: -1 };
  for (i = 0; i < g.length; i++) for (j = 0; j <= 50; j++) {
    if (!g[i][j]) continue;
    var k = 0;
    boucle: for (;;) {
      for (a = i - k - 1; a <= i + k + 1; a++) for (f = j - k - 1; f <= j + k + 1; f++)
        if (a < 0 || a >= g.length || f < 0 || f > 50 || !g[a][f]) break boucle;
      k++;
    }
    if (k > best.k) best = { k: k, angle: i - 90, force: j / 50 };
  }
  dit(n > 0, n + ' réglages réussis sur ' + g.length * 51);
  dit(best.k >= 4, 'marge : ±' + best.k + '° et ±' + best.k * 2 + ' % de force autour de ' + best.angle + '° / ' + Math.round(best.force * 100) + ' %');
  var c = niv.astres.filter(function (s) { return s.cible; })[0];
  var droit = Math.atan2(niv.depart.y - c.y, c.x - niv.depart.x) * 180 / Math.PI, rate = true;
  for (a = droit - 2; a <= droit + 2; a += .5) for (j = 0; j <= 50; j++) if (fin(niv, a, j / 50) === 'cible') rate = false;
  dit(rate, 'viser tout droit (' + droit.toFixed(1) + '° ± 2°) échoue à toutes les forces : la gravité compte');
  var tout = true;
  for (a = -4; a <= 4; a++) for (j = -4; j <= 4; j++) if (fin(niv, niv.aide.angle + a, niv.aide.force + j / 50) !== 'cible') tout = false;
  dit(tout, 'le lancer d’aide (' + niv.aide.angle + '° / ' + Math.round(niv.aide.force * 100) + ' %) réussit, avec ±4° et ±8 % autour');
  var t = P.lancer(niv, niv.aide.angle, niv.aide.force).t;
  dit(t > 1.2 && t < 9, 'durée du vol d’aide : ' + t.toFixed(1) + ' s');
});

console.log('Lancer « poussee » (4 ans, trois boutons)');
(function () {
  var niv = N.poussee, c = niv.choix, d;
  function tous(f, voulu) { for (d = -3; d <= 3; d++) for (var a = -2; a <= 2; a++) if (fin(niv, niv.angle + a, f + d / 100) !== voulu) return false; return true; }
  dit(fin(niv, niv.angle, c.petit) === 'astre' && P.lancer(niv, niv.angle, c.petit).astre === 'terre', 'petite poussée : la fusée retombe sur la Terre');
  dit(tous(c.moyen, 'cible'), 'poussée moyenne : la Lune est atteinte (les boutons sont exacts ; encore vrai à ±3 % de force et ±2°)');
  dit(fin(niv, niv.angle, c.grand) === 'perdu', 'grande poussée : la fusée dépasse la Lune');
  var t = P.lancer(niv, niv.angle, c.moyen).t; dit(t > 1.5 && t < 8, 'durée du bon vol : ' + t.toFixed(1) + ' s');
})();

console.log(ok ? '\nTous les lancers sont réussissables.' : '\nÀ corriger.');
process.exit(ok ? 0 : 1);
