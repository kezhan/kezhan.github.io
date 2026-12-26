// L'atelier des mosaïques, la série difficile : nombres négatifs, binaire, quarts de tour, agrandir et réduire, miroir en diagonale, boucles.
// Même principe que modeles.js : chaque étape est retirée au sort à chaque partie ; verifier.js relit chaque consigne sans se servir de ces fonctions.
(function () {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, M = node ? require('./modeles.js') : window.Modeles;
  var MOINS = '\u2212', INS = '\u00a0';
  function relatif(n) { return n < 0 ? MOINS + (-n) : String(n); }
  // la case du milieu s'appelle (0 ; 0) ; à droite et en haut les nombres montent, à gauche et en bas ils sont négatifs
  function coord(c, r, cols, rows) { return { x: c - (cols - 1) / 2, y: (rows - 1) / 2 - r }; }
  function nomRepere(c, r, cols, rows) { var p = coord(c, r, cols, rows); return '(' + relatif(p.x) + INS + ';' + INS + relatif(p.y) + ')'; }
  function choixRepere(c, r, cols, rows) {
    var mx = cols - 1 - c, my = rows - 1 - r, bon = nomRepere(c, r, cols, rows), out = [bon];
    // les pièges : x et y échangés, le signe oublié devant x, le signe oublié devant y
    var p = coord(c, r, cols, rows);
    [[p.y, p.x], [-p.x, p.y], [p.x, -p.y], [-p.x, -p.y], [p.y, -p.x], [p.x, p.y - 1], [p.x - 1, p.y], [p.x + 1, p.y + 1]].forEach(function (q) {
      var n = '(' + relatif(q[0]) + INS + ';' + INS + relatif(q[1]) + ')'; if (out.length < 4 && out.indexOf(n) < 0) out.push(n);
    });
    var dec = (mx * 3 + my * 5) % 4; return out.slice(dec).concat(out.slice(0, dec));
  }
  function questionRepere(type, cols, rows, deja, h) {
    for (var essai = 0; essai < 600; essai++) {
      var c = Math.min(cols - 1, Math.floor(h() * cols)), r = Math.min(rows - 1, Math.floor(h() * rows)), p = coord(c, r, cols, rows), n = nomRepere(c, r, cols, rows);
      if ((p.x < 0 || p.y < 0) && p.x !== p.y && p.x !== -p.y && (deja.indexOf(n) < 0 || essai > 400)) return { t: type, c: n, col: c, lig: r };
    }
    return { t: type, c: nomRepere(0, 1, cols, rows), col: 0, lig: 1 };
  }

  // un quart de tour à droite, à gauche, ou un demi-tour (images carrées)
  function tourner(img, tour) {
    var n = img.length, out = [], r, c, l;
    for (r = 0; r < n; r++) { for (l = '', c = 0; c < n; c++) l += tour === 'D' ? img[n - 1 - c].charAt(r) : tour === 'G' ? img[c].charAt(n - 1 - r) : img[n - 1 - r].charAt(n - 1 - c); out.push(l); }
    return out;
  }
  // la case du modèle qui arrive en (c, r)
  function origine(c, r, n, tour) { return tour === 'D' ? { c: r, r: n - 1 - c } : tour === 'G' ? { c: n - 1 - r, r: c } : { c: n - 1 - c, r: n - 1 - r }; }
  var TOURS = { D: 'un quart de tour vers la droite', G: 'un quart de tour vers la gauche', 2: 'un demi-tour' };
  function grossir(img, f) {
    var out = [];
    img.forEach(function (l) { var g = l.split('').map(function (k) { return new Array(f + 1).join(k); }).join(''); for (var i = 0; i < f; i++) out.push(g); });
    return out;
  }
  // une ligne de code : des suites [n, couleur] et des boucles { fois, de: [...] }, qui peuvent s'emboîter
  function derouler(bouts) { return bouts.map(function (b) { return Array.isArray(b) ? new Array(b[0] + 1).join(b[1]) : new Array(b.fois + 1).join(derouler(b.de)); }).join(''); }
  function texteBoucle(bouts) { return bouts.map(function (b) { return Array.isArray(b) ? M.texteSuite({ n: b[0], c: b[1] }) : b.fois + ' fois (' + texteBoucle(b.de) + ')'; }).join(', '); }
  function teinterCode(bouts, table) { return bouts.map(function (b) { return Array.isArray(b) ? [b[0], table[b[1]] || b[1]] : { fois: b.fois, de: teinterCode(b.de, table) }; }); }
  function nombreDe(ligne) { return ligne.split('').reduce(function (s, k) { return s * 2 + (k === '.' ? 0 : 1); }, 0); }
  function poids(cols) { var p = []; for (var i = cols - 1; i >= 0; i--) p.push(Math.pow(2, i)); return p; }
  function somme(n) { var l = []; for (var p = 1024; p >= 1; p /= 2) if (n >= p) { l.push(p); n -= p; } return l.length ? l.join(' + ') : '0'; }
  function echanger(img, a, b) { return img.map(function (l) { return l.split('').map(function (k) { return k === a ? b : k === b ? a : k; }).join(''); }); }

  var I = {
    cle: ['.OOO...', '.O.O...', '.OOO...', '..J....', '..J....', '..JJ...', '..JJ...'],
    envahisseur: ['...VV...', '..VVVV..', '.VVVVVV.', 'VV.VV.VV', 'VVVVVVVV', '..V..V..', '.V.VV.V.', 'V.V..V.V'],
    canard: ['..JJ...', '.JNJ...', 'OJJJ...', '..JJ..J', '..JJJJJ', '..JJJJ.', '...OO..'],
    champi: ['.RR.', 'RWRR', 'RRRW', '.SS.'],
    manchot: ['.NNNN.', '.NWWN.', 'NWOOWN', 'NWWWWN', '.NWWN.', '.O..O.'],
    note: ['..TTT', '..T.T', '..T.T', '..T..', 'TTT..', 'TTT..'],
    feuille: ['VV.....', 'VJVV...', '.VJVRV.', '.VVJVVO', '..RVJVV', '..VVVJV', '...OVVM'],
    voiture: ['........', '..RRRR..', '..RCCR..', 'RRRRRRRJ', 'RRRRRRRR', '.NN..NN.', '........', '........'],
    bateau: ['WWRWWW', 'WWRRWW', 'WWRRRW', 'WWRWWW', 'JJJJJJ', 'BBBBBB'],
    maison: ['.....M.', '..RR.M.', '.RRRRM.', 'RRRRRR.', '.JJJJ..', '.JBJJ..', '.JJJJ..'],
    perroquet: ['...RR....', '..RWNO...', '..RRROO..', '.RRRR....', 'BBRRRR...', 'BBBRRR...', '.JBBRR...', '..JJVV...', '....VV...']
  };
  var TAPIS = [
    [{ fois: 6, de: [[1, 'R'], [1, 'J']] }], [{ fois: 3, de: [[2, 'B'], [2, 'W']] }], [{ fois: 2, de: [[1, 'R'], [4, 'J'], [1, 'R']] }],
    [{ fois: 4, de: [[1, 'V'], [2, 'J']] }], [{ fois: 2, de: [{ fois: 2, de: [[1, 'R'], [1, 'B']] }, [2, 'J']] }], [[1, 'V'], { fois: 5, de: [[1, 'W'], [1, 'B']] }, [1, 'V']]
  ];
  var ETAPES = [
    { id: 'repere', type: 'repere', titre: 'En dessous de zéro', image: I.perroquet, teintes: { B: ['B', 'C', 'T'] }, fin: 'À gauche et en bas de zéro, les nombres sont négatifs : le nombre de la colonne se dit toujours en premier.' },
    { id: 'cleNeg', type: 'codeNeg', titre: 'La clé des coordonnées', image: I.cle, retourne: true, teintes: { O: ['O', 'R', 'T'], J: ['J', 'V'] }, fin: 'Une clé ! Avec deux nombres, on désigne n’importe quelle case.' },
    { id: 'binaire', type: 'binaire', titre: 'Des zéros et des uns', image: I.envahisseur, teintes: { V: ['V', 'T', 'B', 'R', 'O'] }, fin: 'Voilà comment un ordinateur garde une image : un 1 pour une case allumée, un 0 pour une case éteinte.' },
    { id: 'tour1', type: 'rotation', titre: 'Le quart de tour', source: I.canard, tours: ['D', 'G'], retourne: true, fin: 'Le canard a fait {tour}. Il a la même forme et la même taille : seule sa position a changé.' },
    { id: 'fois3', type: 'echelle', titre: 'Trois fois plus grand', petit: I.champi, facteur: 3, retourne: true, teintes: { R: ['R', 'P', 'T'] }, fin: 'Trois fois plus large et trois fois plus haut : chaque case en est devenue 9, pas 3 !' },
    { id: 'moitie', type: 'echelle', titre: 'Deux fois plus petit', petit: I.manchot, facteur: 0.5, teintes: { N: ['N', 'B', 'T'] }, fin: 'Le même manchot, réduit de moitié : quatre cases sont devenues une seule.' },
    { id: 'nombres', type: 'nombres', titre: 'Une ligne, un nombre', image: I.note, retourne: true, teintes: { T: ['T', 'B', 'V', 'R'] }, fin: 'Une note de musique ! Chaque nombre s’écrit d’une seule façon avec 16, 8, 4, 2 et 1.' },
    { id: 'diagonale', type: 'diagonale', titre: 'Le miroir penché', image: I.feuille, teintes: { R: ['R', 'P', 'T'], V: ['V', 'C'] }, fin: 'Dans ce miroir, B4 devient D2 : la colonne et la ligne échangent leur place.' },
    { id: 'boucles', type: 'boucles', titre: 'Le tapis en boucles', code: TAPIS, teintes: { R: ['R', 'O', 'T'], B: ['B', 'N'] }, fin: 'Une boucle dit « recommence » : le code est plus court que le tapis.' },
    { id: 'voiture', type: 'rotation', titre: 'La voiture se retourne', source: I.voiture, tours: ['2'], retourne: true, teintes: { R: ['R', 'B', 'V', 'T'] }, fin: 'Un demi-tour, c’est deux quarts de tour : le haut passe en bas et la gauche passe à droite.' },
    { id: 'deuxBits', type: 'deuxBits', titre: 'Quatre couleurs, deux chiffres', image: I.bateau, retourne: true, fin: 'Avec deux chiffres, on code 4 couleurs. Avec trois chiffres, on en coderait 8 !' },
    { id: 'compose', type: 'compose', titre: 'La maison penchée', source: I.maison, tours: ['D', 'G', '2'], echange: ['R', 'B'], retourne: true, fin: 'Deux transformations à la suite : tu programmes les images comme un ordinateur !' }
  ];
  var TYPES = {}; ETAPES.forEach(function (e) { TYPES[e.type] = 1; });

  function un(h, l) { return l[Math.min(l.length - 1, Math.floor(h() * l.length))]; }
  function calculer(t) {
    if (t.type === 'rotation') t.image = tourner(t.source, t.tour);
    if (t.type === 'compose') t.image = echanger(tourner(t.source, t.tour), t.echange[0], t.echange[1]);
    if (t.type === 'echelle') { t.source = t.facteur < 1 ? grossir(t.petit, 1 / t.facteur) : t.petit; t.image = t.facteur < 1 ? t.petit : grossir(t.petit, t.facteur); }
    if (t.type === 'boucles') t.image = t.code.map(derouler);
    return t;
  }
  ETAPES.forEach(function (e) { if (e.tours) e.tour = e.tours[0]; calculer(e); });

  var ancien = M.tirer;
  M.tirer = function (e, h) {
    if (!TYPES[e.type]) return ancien(e, h);
    h = h || Math.random;
    var t = {}, table = {}, k;
    for (k in e) t[k] = e[k];
    for (k in e.teintes || {}) table[k] = un(h, e.teintes[k]);
    t.retourne = e.retourne && h() < 0.5 ? 1 : 0;
    (e.type === 'echelle' ? ['petit'] : e.source ? ['source'] : e.type === 'boucles' ? [] : ['image']).forEach(function (champ) { t[champ] = M.teinter(e[champ], table); if (t.retourne) t[champ] = M.retourner(t[champ]); });
    if (e.code) t.code = M.melanger(e.code, h).map(function (l) { return teinterCode(l, table); });
    if (e.tours) t.tour = un(h, e.tours);
    if (e.type === 'diagonale') t.cote = h() < 0.5 ? 1 : 0;           // 0 : le bas est donné ; 1 : le haut
    if (e.type === 'deuxBits') { t.legende = {}; M.melanger(['00', '01', '10', '11'], h).forEach(function (b, i) { t.legende['WRJB'.charAt(i)] = b; }); }
    calculer(t);
    if (e.type === 'repere') { var deja = []; t.questions = ['touche'].concat(M.melanger(['touche', 'touche', 'nom', 'nom', 'nom'], h)).map(function (ty) { var q = questionRepere(ty, t.image[0].length, t.image.length, deja, h); deja.push(q.c); return q; }); }
    t.fin = e.fin.replace('{tour}', TOURS[t.tour]);
    return t;
  };
  // celles qui se colorient puis se vérifient (toutes, sauf les questions du repère)
  M.PEINTES9 = Object.keys(TYPES).filter(function (k) { return k !== 'repere'; });
  M.ETAPES['9'] = ETAPES;
  M.relatif = relatif; M.coord = coord; M.nomRepere = nomRepere; M.choixRepere = choixRepere; M.questionRepere = questionRepere; M.origine = origine; M.TOURS = TOURS;
  M.texteBoucle = texteBoucle; M.nombreDe = nombreDe; M.poids = poids; M.somme = somme;
  if (node) module.exports = M;
})();
