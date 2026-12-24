// Le moulin à mots, à 3 ans : six petits sacs, trois questions par série, deux images à chaque fois, et tout est dit.
// Les réussites de ces sacs sont gardées à part (niv[3]) : à 4 ans, les vrais sacs attendent, tout neufs.
(function (racine) {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.MOULIN_DONNEES, MOTS = M.mots, N = 3;
  function g(s) { return '« ' + s + ' »'; }
  function maj(s) { return s.charAt(0).toLocaleUpperCase('fr-FR') + s.slice(1); }
  function melanger(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }

  var SACS = [
    { id: 'ecoute', titre: 'Ouvre l’oreille', quoi: 'Trouve la bonne image', pain: 'baguette' },
    { id: 'bruits', titre: 'Qui fait ce bruit ?', quoi: 'Miaou ! Toc, toc, toc !', pain: 'brioche' },
    { id: 'moud', titre: 'Le mot en morceaux', quoi: 'Ba… teau : quel mot ?', pain: 'tartelette' },
    { id: 'echo', titre: 'Ça finit pareil', quoi: 'Les mots qui riment', pain: 'croissant' },
    { id: 'tete', titre: 'Ça commence par…', quoi: 'Le premier morceau du mot', pain: 'bretzel' },
    { id: 'long', titre: 'Le mot le plus long', quoi: 'Écoute, sans regarder la taille', pain: 'cookie' }
  ];
  var LOIN = ['chat', 'bateau', 'maison', 'ballon', 'poisson', 'papillon', 'souris', 'pain', 'velo', 'robot', 'chapeau', 'lit', 'elephant', 'escargot'];
  // Des mots qui commencent par le même morceau, et des mots qui ne changent que par un petit son.
  var TETES = [['bateau', 'balai'], ['mouton', 'moulin'], ['chapeau', 'chateau'], ['canard', 'cadeau'], ['papillon', 'parapluie'], ['ballon', 'bateau']];
  var VOISINS = [['bateau', 'gateau'], ['lapin', 'sapin'], ['poisson', 'maison'], ['chat', 'rat'], ['main', 'pain'], ['loup', 'chou'], ['dent', 'gant'], ['gateau', 'cadeau'], ['roi', 'noix']];
  var BRUITS = { chat: 'miaou', mouton: 'bê, bê', canard: 'coin, coin', loup: 'aouh', velo: 'dring, dring', marteau: 'toc, toc, toc', feu: 'crac, crac', robot: 'bip, bip', ballon: 'boum, boum', guitare: 'gling, gling' };
  var BETES = ['chat', 'mouton', 'canard', 'loup'], CHOSES = ['velo', 'marteau', 'feu', 'robot', 'ballon', 'guitare'];
  // Un petit mot pour une grande chose, un grand mot pour une petite : c'est l'oreille qui compte. [court, long]
  var LONGS = { 1: [['chat', 'elephant'], ['lit', 'papillon'], ['pain', 'chocolat'], ['nez', 'parapluie'], ['de', 'domino']], 2: [['loup', 'escargot'], ['roi', 'champignon'], ['feu', 'papillon'], ['lit', 'domino'], ['chat', 'ananas']],
    3: [['roi', 'fourmi'], ['loup', 'souris'], ['maison', 'champignon'], ['chateau', 'papillon'], ['bateau', 'escargot']] };
  function morceaux(k) { return MOTS[k].so || MOTS[k].s; }
  // Écrit, on montre les vraies syllabes ; dit, on donne à la voix ce qu'elle lit bien (« mè… son »).
  function epele(k, dit) { return maj((dit ? morceaux(k).map(M.dit) : morceaux(k)).join('… ')) + '.'; }
  function ecritDit(f) { return [f(false), f(true)]; }   // le texte écrit, puis le texte dit
  function paires(t, alea) {      // n paires sans jamais deux fois la même bonne réponse
    var pris = {}, r = []; melanger(t, alea).forEach(function (p) { var d = melanger(p, alea); if (r.length < N && !pris[d[0]]) { pris[d[0]] = 1; r.push(d); } }); return r;
  }
  function hasard(liste, va, alea) {      // des paires tirées d'une liste : la réponse, puis une autre image qui convient
    return melanger(liste, alea).slice(0, N).map(function (k) { return [k, melanger(liste.filter(function (x) { return x !== k && va(k, x); }), alea)[0]]; });
  }
  function q(o, bon, autre, alea) { o.t = 'images'; o.genre = 'petit'; o.bon = bon; o.cible = o.cible || null; o.choix = melanger([bon, autre], alea); return o; }

  var FABRIQUES = {
    ecoute: function (niv, alea) {
      var p = niv === 1 ? hasard(LOIN, function (a, b) { return MOTS[a].a !== MOTS[b].a && M.rime(a) !== M.rime(b); }, alea) : paires(niv === 2 ? TETES : VOISINS, alea);
      return p.map(function (d) { var m = M.le(d[0]); return q({ texte: 'Où est ' + m + ' ?', oui: 'Oui ! C’est ' + m + '.', non: 'Ça, c’est ' + M.le(d[1]) + '. Écoute bien : ' + m + '.' }, d[0], d[1], alea); });
    },
    bruits: function (niv, alea) {
      var liste = niv === 1 ? BETES : niv === 2 ? CHOSES : BETES.concat(CHOSES);
      return hasard(liste, function () { return true; }, alea).map(function (d) { var b = BRUITS[d[0]];
        return q({ texte: 'Écoute : ' + g(b) + ' ! Qu’est-ce que c’est ?', oui: 'Oui ! C’est ' + M.le(d[0]) + ' : ' + b + ' !', non: maj(M.le(d[1])) + ' fait ' + g(BRUITS[d[1]]) + '. On cherche ' + g(b) + '.' }, d[0], d[1], alea); });
    },
    moud: function (niv, alea) {
      var deux = LOIN.filter(function (k) { return morceaux(k).length === 2; }).concat('lapin', 'sapin', 'mouton'), trois = ['papillon', 'elephant', 'escargot', 'chocolat', 'domino', 'champignon', 'pantalon'];
      var p = niv === 2 ? paires(TETES, alea) : hasard(niv === 1 ? deux : trois, function (a, b) { return morceaux(a)[0] !== morceaux(b)[0] && M.rime(a) !== M.rime(b); }, alea);
      return p.map(function (d) { var s = function (v) { return epele(d[0], v); };
        return q({ texte: ecritDit(function (v) { return 'Le moulin a coupé un mot : ' + g(s(v).slice(0, -1)) + '. Quel mot est-ce ?'; }), oui: ecritDit(function (v) { return s(v) + ' ' + maj(MOTS[d[0]].m) + ' ! Bravo !'; }),
          non: ecritDit(function (v) { return 'Ça, c’est ' + g(MOTS[d[1]].m) + '. Écoute encore : ' + g(s(v).slice(0, -1)) + '.'; }) }, d[0], d[1], alea); });
    },
    echo: function (niv, alea) {
      return M.fabriquer('rime', 1, alea).slice(0, N).map(function (x) { var a = MOTS[x.cible].m, b = MOTS[x.bon].m, k = x.choix.filter(function (z) { return z !== x.bon; })[0], m = MOTS[k].m;
        return q({ cible: x.cible, texte: 'Quel mot finit comme ' + g(a) + ' ?', oui: 'Oui ! ' + maj(a) + ', ' + b + ' : ça finit pareil !', non: maj(a) + ', ' + m + ' : ça ne finit pas pareil. Essaie : ' + a + ', ' + b + '.' }, x.bon, k, alea); });
    },
    tete: function (niv, alea) {
      var tetes = ['bateau', 'mouton', 'chapeau', 'canard', 'lapin', 'souris', 'tapis', 'velo', 'robot', 'domino', 'papillon', 'pantalon', 'gateau', 'sapin'];
      var va = function (a, b) { if (MOTS[a].a === MOTS[b].a || M.dit(morceaux(a)[0]) === M.dit(morceaux(b)[0])) return false; return niv === 3 ? M.rime(a) === M.rime(b) || MOTS[a].v[0] === MOTS[b].v[0] : MOTS[a].v[0] !== MOTS[b].v[0]; };
      return hasard(tetes.filter(function (k) { return tetes.some(function (x) { return x !== k && va(k, x); }); }), va, alea).map(function (d) { var s = function (i, v) { var m = morceaux(d[i])[0]; return g(v ? M.dit(m) : m); };
        return q({ texte: ecritDit(function (v) { return 'Quel mot commence par ' + s(0, v) + ' ?'; }), oui: ecritDit(function (v) { return 'Oui ! ' + epele(d[0], v) + ' ' + maj(MOTS[d[0]].m) + ' !'; }),
          non: ecritDit(function (v) { return maj(MOTS[d[1]].m) + ' commence par ' + s(1, v) + '. On cherche ' + s(0, v) + '.'; }) }, d[0], d[1], alea); });
    },
    long: function (niv, alea) {
      return melanger(LONGS[niv], alea).slice(0, N).map(function (d) { return q({ texte: 'Quel mot est le plus long à dire ?', oui: ecritDit(function (v) { return 'Oui ! ' + epele(d[1], v) + ' C’est long à dire !'; }),
          non: ecritDit(function (v) { return epele(d[0], v) + ' C’est vite dit ! ' + epele(d[1], v) + ' Voilà le plus long.'; }), epele: true }, d[1], d[0], alea); });
    }
  };
  var PETITS = { sacs: SACS, longueur: N, fabriques: FABRIQUES, morceaux: morceaux, epele: epele, brut: { TETES: TETES, VOISINS: VOISINS, BRUITS: BRUITS, LONGS: LONGS } };
  if (typeof module !== 'undefined' && module.exports) module.exports = PETITS; else racine.MOULIN_PETITS = PETITS;
})(typeof window !== 'undefined' ? window : this);
