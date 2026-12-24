// La fabrique des syllabes, pour les tout-petits (3 ans) : six machines, trois pièces chacune, deux caisses à chaque fois. Tout est dit à voix haute.
// Ajouté à donnees.js ; lu par le jeu et par verifier.js.
(function (racine) {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, L = noeud ? require('./donnees.js') : racine.Lecture;
  var mot = L.mot, leMot = L.leMot, melange = L.melange;
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function deux(bon, faux, genre, h) { return melange([{ k: genre, v: bon, ok: true }, { k: genre, v: faux, ok: false }], h); }

  // deux dessins qui ne se ressemblent ni à l'œil ni à l'oreille
  var PAIRES = [['chat', 'moto'], ['lapin', 'table'], ['ballon', 'maison'], ['pomme', 'velo'], ['souris', 'train'], ['fleur', 'robot'], ['vache', 'lune'], ['bateau', 'canard'], ['mouton', 'chapeau'], ['tortue', 'avion'], ['soleil', 'pantalon'], ['gateau', 'elephant']];
  function ecoute(h) {
    var out = [];
    PAIRES.forEach(function (p) { [0, 1].forEach(function (i) {
      var a = p[i], b = p[1 - i];
      out.push({ id: 'mot-' + a, k: 'choix', court: 'Touche ' + leMot(a) + '.', dit: 'Touche ' + leMot(a) + '.', montre: { parole: true }, options: deux(a, b, 'image', h),
        aide: function () { return 'Ça, c’est ' + leMot(b) + '. Cherche ' + leMot(a) + '.'; }, fin: { image: a, legende: mot(a), dit: 'Oui ! ' + maj(leMot(a)) + '.' } });
    }); });
    return out;
  }
  // où est-il ? combien ? [ce qu'on entend, la bonne scène, l'autre scène, ce que montre l'autre]
  var T = ['table', 100, 86, 1];
  var OU = [
    ['le chat sous la table', [T, ['chat', 100, 104, .48]], [T, ['chat', 100, 42, .5]], 'sur la table', 'sous la table'], ['le chat sur la table', [T, ['chat', 100, 42, .5]], [T, ['chat', 100, 104, .48]], 'sous la table', 'sur la table'],
    ['le ballon sur la table', [T, ['ballon', 100, 49, .42]], [T, ['ballon', 100, 108, .42]], 'sous la table', 'sur la table'], ['le ballon sous la table', [T, ['ballon', 100, 108, .42]], [T, ['ballon', 100, 49, .42]], 'sur la table', 'sous la table'],
    ['le gâteau sur la table', [T, ['gateau', 100, 44, .5]], [T, ['gateau', 100, 108, .42]], 'sous la table', 'sur la table'], ['la souris sous la table', [T, ['souris', 100, 110, .45]], [T, ['souris', 100, 48, .45]], 'sur la table', 'sous la table']
  ];
  function place(h) {
    return OU.map(function (d, i) {
      return { id: 'place-' + i, k: 'choix', large: true, court: 'Touche ' + d[0] + '.', dit: 'Touche ' + d[0] + '.', montre: { parole: true }, options: melange([{ k: 'scene', v: d[1], ok: true }, { k: 'scene', v: d[2], ok: false }], h),
        aide: function () { return 'Là, il est ' + d[3] + '. Cherche l’image où il est ' + d[4] + '.'; }, fin: { scene: d[1], dit: 'Oui ! ' + maj(d[0]) + '.' } };
    }).map(function (x, i) { if (i === 5) x.aide = function () { return 'Là, elle est sur la table. Cherche l’image où elle est sous la table.'; }; return x; });
  }
  var OBJETS = [['pomme', 'une pomme', 'deux pommes'], ['fleur', 'une fleur', 'deux fleurs'], ['ballon', 'un ballon', 'deux ballons'], ['chat', 'un chat', 'deux chats'], ['etoile', 'une étoile', 'deux étoiles'], ['tortue', 'une tortue', 'deux tortues']];
  function combien(h) {
    var out = [];
    OBJETS.forEach(function (o) {
      var s = [[[o[0], 100, 74, .6]], [[o[0], 56, 74, .5], [o[0], 144, 74, .5]]];
      [0, 1].forEach(function (i) { out.push({ id: 'combien-' + o[0] + i, k: 'choix', large: true, n: i + 1, court: 'Touche l’image avec ' + o[1 + i] + '.', dit: 'Touche l’image avec ' + o[1 + i] + '.', montre: { parole: true }, options: melange([{ k: 'scene', v: s[i], ok: true }, { k: 'scene', v: s[1 - i], ok: false }], h),
        aide: function () { return 'Là, il y a ' + o[2 - i] + '. Cherche ' + o[1 + i] + '.'; }, fin: { scene: s[i], dit: 'Oui ! ' + maj(o[1 + i]) + '.' } }); });
    });
    return out;
  }
  // un mot, puis deux dessins : l'un finit pareil (ou commence pareil), l'autre pas
  var FINS = [['bateau', 'chapeau', 'lune'], ['gateau', 'bateau', 'tortue'], ['chapeau', 'gateau', 'souris'], ['mouton', 'ballon', 'velo'], ['ballon', 'papillon', 'chat'], ['pantalon', 'mouton', 'robot'], ['lapin', 'main', 'fusee'], ['main', 'lapin', 'moto'], ['fusee', 'epee', 'maison']];
  var DEBUTS = [['moto', 'mouton', 'chat'], ['souris', 'soleil', 'pomme'], ['velo', 'vache', 'robot'], ['pomme', 'papillon', 'lune'], ['tortue', 'tomate', 'ballon'], ['ballon', 'bateau', 'souris'], ['lapin', 'lune', 'fusee'], ['robot', 'radis', 'moto'], ['chat', 'chapeau', 'velo']];
  function pareil(id, liste, debut, fin) {
    return function (h) {
      return liste.map(function (d) {
        var o = deux(d[1], d[2], 'image', h), phrase = debut ? 'Qu’est-ce qui commence comme ' + mot(d[0]) + ' ?' : 'Qu’est-ce qui finit comme ' + mot(d[0]) + ' ?';
        return { id: id + '-' + d[0], k: 'choix', court: phrase, dit: phrase + ' ' + maj(mot(o[0].v)) + ', ou ' + mot(o[1].v) + ' ?', montre: { image: d[0], legende: mot(d[0]) }, options: o, modele: d[0],
          aide: function () { return maj(mot(d[0])) + ', ' + mot(d[2]) + ' : ça ne ' + fin + ' pas pareil. Écoute : ' + mot(d[0]) + ', ' + mot(d[1]) + '.'; }, fin: { image: d[1], legende: mot(d[1]), dit: maj(mot(d[0])) + ', ' + mot(d[1]) + ' : ça ' + fin + ' pareil !' } };
      });
    };
  }
  // la même lettre : on regarde sa forme, on entend son nom
  var LETTRES = [['O', 'I', 'toute ronde'], ['I', 'O', 'droite comme un bâton'], ['A', 'O', 'pointue comme un toit'], ['S', 'I', 'comme un serpent'], ['U', 'A', 'creuse comme un bol'], ['M', 'O', 'avec deux montagnes'], ['V', 'O', 'pointue en bas']];
  function forme(h) {
    return LETTRES.map(function (d) {
      return { id: 'forme-' + d[0], k: 'choix', court: 'Trouve la même lettre.', dit: 'Regarde cette lettre : ' + d[0] + ', ' + d[2] + '. Trouve la même.', montre: { grande: d[0] }, options: deux(d[0], d[1], 'lettre', h),
        aide: function () { return 'Celle-là, c’est ' + d[1] + '. Cherche ' + d[0] + ', ' + d[2] + '.'; }, fin: { texte: d[0], dit: 'Oui ! C’est la lettre ' + d[0] + '.' } };
    });
  }
  L.ETAPES[3] = [
    { titre: 'Écoute le mot', signe: '♪', dessin: 'chat', but: 3, lecon: 'Écoute bien. Je dis un mot, et tu touches le bon dessin.', retiens: 'Chaque chose a son mot. On l’écoute jusqu’au bout.', reserve: ecoute },
    { titre: 'Un ou deux ?', signe: '1 2', dessin: 'pomme', but: 3, lecon: 'Regarde les images. Il y en a un, ou deux ?', retiens: 'Un chat, deux chats : on compte avec les yeux.', reserve: combien },
    { titre: 'Sur ou sous ?', signe: '↑ ↓', dessin: 'table', but: 3, lecon: 'Sur la table, c’est au-dessus. Sous la table, c’est en dessous. Écoute, puis touche la bonne image.', retiens: 'Sur, c’est au-dessus. Sous, c’est en dessous.', reserve: place },
    { titre: 'La même lettre', signe: 'O', but: 3, lecon: 'Les lettres ont des formes. Regarde bien, et trouve la même.', retiens: 'Chaque lettre a sa forme : O est tout rond, I est tout droit.', reserve: forme },
    { titre: 'Ça finit pareil', signe: '…eau', dessin: 'bateau', but: 3, lecon: 'Bateau, chapeau : ça finit pareil ! Écoute la fin des mots.', retiens: 'Bateau, chapeau, gâteau : ces mots finissent pareil.', reserve: pareil('rime', FINS, false, 'finit') },
    { titre: 'Ça commence pareil', signe: 'mo…', dessin: 'moto', but: 3, lecon: 'Moto, mouton : ça commence pareil ! Écoute le début des mots.', retiens: 'Moto, mouton : ces mots commencent pareil.', reserve: pareil('pareil', DEBUTS, true, 'commence') }
  ];
  L.ETAPES[3].forEach(function (e, i) { e.memo = i; });
  L.OU = OU;
})(typeof window !== 'undefined' ? window : globalThis);
