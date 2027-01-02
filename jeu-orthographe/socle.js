// La chasse aux mots : ce qui relie les missions d'avant (mots.js, petits.js, grands.js) aux gestes du cirque des mots (../jeu-grammaire/formes.js : ranger, coller, tourner, mettre en ordre).
// Le cirque n'est pas chargé ici, seulement ses gestes : ce petit socle leur donne ce qu'ils attendent. Une mission de gestes est faite par F(), une mission de mots en blocs par B().
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, Mots = node ? require('./grands.js') : racine.Mots; if (node) require('./petits.js');
  function melange(t, rng) { var a = t.slice(), i, j, x; rng = rng || Math.random; for (i = a.length - 1; i > 0; i--) { j = Math.floor(rng() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  var D = {
    Q: {}, REGLES: { 4: {} }, melange: melange, equilibre: function (l, n, rng) { return melange(l, rng).slice(0, n); },
    mission: function (serie, id, titre, sous, icone, base, retenir) { return { id: id, titre: titre, icone: icone, retenir: retenir }; },
    question: function (it, rng) { var q = D.Q[it.k](it, rng || Math.random); q.item = it; return q; }
  };
  if (node) new Function('window', 'module', require('fs').readFileSync(require('path').join(__dirname, '../jeu-grammaire/formes.js'), 'utf8'))({ Cirque: D }, undefined);
  else racine.Cirque = D;

  // une mission de gestes : 4 questions s'il faut ranger, 5 sinon
  function F(geste, serie, id, titre, icone, f, retenir) {
    var m = D.fiche(geste, serie, id, titre, '', icone, f, retenir); m.s = f.savoir; m.lot = geste === 'ranger' ? 4 : 5; m.consigne = f.consigne; return m;
  }
  // une mission de mots en blocs : chaque bloc est un son, ou un morceau qui a un sens.    lignes : ['b a t eau', 'ou on' (blocs en trop), image ou définition, explication]
  function B(serie, id, titre, icone, savoir, consigne, lignes, retenir) {
    var q = lignes.map(function (l) { var b = l[0].split(' '), o = { t: 'dictee', ecrit: b.join(''), blocs: b, plus: l[1].split(' '), aide: l[3] }; if (Mots.LEX[l[2]]) { o.img = l[2]; o.sens = ''; } else o.sens = l[2]; return o; });
    return { serie: serie, id: id, titre: titre, icone: icone, s: savoir, consigne: consigne, q: q.slice(0, 5), plus: q.slice(5), retenir: retenir };
  }
  // les questions d'une mission, tirées au sort
  var ancien = Mots.tirage;
  Mots.tirage = function (m, rng) {
    if (!m.fiche) return ancien(m);
    return m.tirage(rng || Math.random, m.lot).map(function (it) { var g = D.question(it, rng); return { t: 'geste', g: g, f: m.fiche, cle: JSON.stringify(it) }; });
  };
  Mots.Gestes = D; Mots.F = F; Mots.B = B;
  if (node) module.exports = Mots;
})(typeof window !== 'undefined' ? window : this);
