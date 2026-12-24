// Le cirque des mots, pour les tout-petits : trois réussites suffisent, deux images à chaque fois, tout est dit à voix haute.
// Ajouté aux numéros de donnees.js (clef 3). Lu par le jeu et par verifier.js.
(function (racine) {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, D = noeud ? require('./donnees.js') : racine.Cirque;
  var O = D.outils, NOMS = D.NOMS, melange = D.melange, maj = O.maj;
  function pioche(t, rng) { return t[Math.floor(rng() * t.length)]; }
  function le(m) { return O.voyelle(m) ? 'l’' + m : O.le(m); }
  function image(m, nom) { return { img: m, nom: nom || le(m) }; }

  // les mots qu'un tout-petit connaît
  var MOTS = ['chat', 'lapin', 'poisson', 'lion', 'poule', 'girafe', 'tortue', 'mouton', 'pomme', 'banane', 'fraise', 'poire', 'cerise', 'chapeau', 'chaussette', 'pantalon', 'robe', 'botte', 'ballon', 'lune', 'étoile', 'bateau', 'gâteau', 'tambour', 'maison', 'fleur', 'voiture', 'vélo', 'train', 'chaise'];
  var LOT = ['chat', 'lapin', 'poisson', 'poule', 'pomme', 'banane', 'fraise', 'poire', 'ballon', 'étoile', 'bateau', 'fleur', 'voiture', 'chaise'];
  // ce qu'on voit, dit en entier : l'image, l'image opposée
  var OPPOSES = [
    ['c-petit', 'c-grand', 'le petit lion', 'le grand lion'], ['c-court', 'c-long', 'le ruban court', 'le ruban long'], ['c-en haut', 'c-en bas', 'la balle en haut', 'la balle en bas'],
    ['c-jour', 'c-nuit', 'le jour', 'la nuit'], ['c-plein', 'c-vide', 'le verre plein', 'le verre vide'], ['c-ouvert', 'c-fermé', 'la malle ouverte', 'la malle fermée'], ['c-content', 'c-triste', 'le clown content', 'le clown triste']
  ];
  var SORTES = { animaux: ['l’animal', 'un animal'], fruits: ['le fruit', 'un fruit'], habits: ['l’habit', 'un habit'] };

  var Q3 = {
    touche: function (it, rng) {
      var o = melange([it.nom, it.autre], rng);
      return { style: 'images', consigne: 'Touche ' + le(it.nom) + '.', options: o.map(function (m) { return image(m); }), bonne: o.indexOf(it.nom),
        aide: 'Ça, c’est ' + le(it.autre) + '. Cherche ' + le(it.nom) + '.', bilan: 'C’est ' + le(it.nom) + ' !' };
    },
    beaucoup: function (it, rng) {
      var m = it.nom, un = O.un(m), des = 'beaucoup de ' + O.plurielNom(m); if (O.voyelle(m)) des = 'beaucoup d’' + O.plurielNom(m);
      var o = melange([{ img: m, n: 1, nom: un }, { img: m, n: 4, nom: des }], rng), veut = it.veut === 'un' ? un : des;
      return { style: 'images', consigne: it.veut === 'un' ? 'Où y a-t-il ' + (NOMS[m].g === 'm' ? 'un seul ' : 'une seule ') + m + ' ?' : 'Où y a-t-il ' + des + ' ?', options: o, bonne: o.map(function (x) { return x.nom; }).indexOf(veut),
        aide: 'Ici, il y a ' + (it.veut === 'un' ? des : NOMS[m].g === 'm' ? 'un seul ' + m : 'une seule ' + m) + '. Cherche ' + veut + '.', bilan: maj(veut) + ' !' };
    },
    oppose: function (it, rng) {
      var p = OPPOSES[it.p], a = it.sens, o = melange([0, 1], rng);
      return { style: 'images', consigne: 'Touche ' + p[2 + a] + '.', options: o.map(function (i) { return image(p[i], p[2 + i]); }), bonne: o.indexOf(a),
        aide: 'Ça, c’est ' + p[3 - a] + '. Cherche ' + p[2 + a] + '.', bilan: 'C’est ' + p[2 + a] + ' !' };
    },
    sorte: function (it, rng) {
      var f = SORTES[it.fam], x = SORTES[NOMS[it.autre].f][1], o = melange([it.nom, it.autre], rng);
      return { style: 'images', consigne: 'Touche ' + f[0] + '.', options: o.map(function (m) { return image(m); }), bonne: o.indexOf(it.nom),
        aide: maj(le(it.autre)) + ', c’est ' + x + '. Cherche ' + f[0] + '.', bilan: maj(le(it.nom)) + ', c’est ' + f[1] + ' !' };
    },
    range: function (it, rng) {
      var m = it.nom, f = NOMS[m].f, o = melange([f, it.contre], rng);
      return { style: 'malles', consigne: 'Où va ' + le(m) + ' ?', dire: 'Où va ' + le(m) + ' ? Avec les ' + o[0] + ', ou avec les ' + o[1] + ' ?', support: { img: m }, options: o.map(function (x) { return { malle: x, t: 'les ' + x }; }), bonne: o.indexOf(f),
        aide: maj(le(m)) + ', c’est ' + SORTES[f][1] + '. Cherche les ' + f + '.', bilan: maj(le(m)) + ' va avec les ' + f + ' !' };
    },
    pas: function (it, rng) {
      var o = melange([it.nom, it.autre], rng), un = O.un(it.nom);
      return { style: 'images', consigne: 'Touche ce qui n’est pas ' + un + '.', options: o.map(function (m) { return image(m); }), bonne: o.indexOf(it.autre),
        aide: 'Ça, c’est ' + un + '. Touche l’autre image.', bilan: maj(le(it.autre)) + ' n’est pas ' + un + ' !' };
    }
  };
  // chaque mot est mis face à un mot d'une autre sorte, choisi d'avance : les exercices restent les mêmes d'une partie à l'autre
  function couples(k, mots) {
    var b = [];
    mots.forEach(function (m, i) { for (var d = 5; d < mots.length + 5; d++) { var x = mots[(i + d) % mots.length]; if (x !== m && NOMS[x].f !== NOMS[m].f) { b.push({ k: k, nom: m, autre: x, c: NOMS[m].f || 'x' }); break; } } });
    return b;
  }
  var FAMILLES = MOTS.filter(function (m) { return NOMS[m].f; });
  var B3 = {
    touche: function () { return couples('touche', MOTS); },
    beaucoup: function () { var b = []; LOT.forEach(function (m) { ['un', 'des'].forEach(function (v) { b.push({ k: 'beaucoup', nom: m, veut: v, c: v }); }); }); return b; },
    oppose: function () { var b = []; OPPOSES.forEach(function (p, i) { b.push({ k: 'oppose', p: i, sens: 0, c: 'p' + i }, { k: 'oppose', p: i, sens: 1, c: 'p' + i }); }); return b; },
    sorte: function () { return couples('sorte', FAMILLES).map(function (x) { x.fam = NOMS[x.nom].f; return x; }); },
    range: function () { var b = []; FAMILLES.forEach(function (m) { Object.keys(SORTES).forEach(function (f) { if (f !== NOMS[m].f) b.push({ k: 'range', nom: m, contre: f, c: NOMS[m].f }); }); }); return b; },
    pas: function () { return couples('pas', MOTS); }
  };
  function m(id, titre, icone, retenir) { return O.mission(3, id, titre, '', icone, B3[id], retenir); }
  D.MISSIONS[3] = [
    m('touche', 'Écoute bien !', 'chat', 'Chaque chose a son nom : le chat, la pomme, le ballon.'),
    m('beaucoup', 'Un ou beaucoup ?', 'cerise', 'Un chat, c’est un seul. Beaucoup de chats, il y en a plein !'),
    m('oppose', 'Petit ou grand ?', 'c-jour', 'Petit et grand, jour et nuit : ce sont des contraires.'),
    m('sorte', 'C’est quoi ?', 'fraise', 'Le chat est un animal, la pomme est un fruit, la robe est un habit.'),
    m('range', 'On range !', 'malle', 'Les animaux vont ensemble, les fruits aussi, les habits aussi.'),
    m('pas', 'Pas celui-là !', 'botte', 'Avec le petit mot « pas », on cherche l’autre image.')
  ];
  D.REGLES[3] = { objectif: 3, total: 4, lot: 4, court: true };
  Object.keys(Q3).forEach(function (k) { D.Q[k] = Q3[k]; });
  D.OPPOSES = OPPOSES;
})(typeof window !== 'undefined' ? window : this);
