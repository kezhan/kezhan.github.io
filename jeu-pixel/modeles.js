// L'atelier des mosaïques : les couleurs, les images et les étapes des deux âges.
// Une image est une liste de lignes ; chaque lettre est un carreau ('.' = case vide).
// Les codes (case par case, ligne par ligne, dictée) sont fabriqués ici à partir de l'image :
// verifier.js les relit comme un enfant et contrôle que l'on retombe bien sur l'image.
(function (racine) {
  'use strict';

  var COULEURS = {
    R: { nom: 'rouge', fem: 'rouge', plur: 'rouges', hex: '#e5484d' },
    O: { nom: 'orange', fem: 'orange', plur: 'orange', hex: '#f08a24' },
    J: { nom: 'jaune', fem: 'jaune', plur: 'jaunes', hex: '#f7c62f' },
    V: { nom: 'vert', fem: 'verte', plur: 'verts', hex: '#3fae5a' },
    B: { nom: 'bleu', fem: 'bleue', plur: 'bleus', hex: '#2f6fde' },
    C: { nom: 'turquoise', fem: 'turquoise', plur: 'turquoise', hex: '#35c4cf' },
    T: { nom: 'violet', fem: 'violette', plur: 'violets', hex: '#8e5bd0' },
    P: { nom: 'rose', fem: 'rose', plur: 'roses', hex: '#f283b6' },
    M: { nom: 'marron', fem: 'marron', plur: 'marron', hex: '#8a5a3c' },
    N: { nom: 'noir', fem: 'noire', plur: 'noirs', hex: '#2b2140' },
    W: { nom: 'blanc', fem: 'blanche', plur: 'blancs', hex: '#fbf7ee' },
    G: { nom: 'gris', fem: 'grise', plur: 'gris', hex: '#9aa3b2' },
    S: { nom: 'beige', fem: 'beige', plur: 'beiges', hex: '#e8c99a' }
  };
  var LETTRES = 'ABCDEFGHIJKLMNOP';

  function nomCase(c, r) { return LETTRES.charAt(c) + (r + 1); }
  function largeur(img) { return img[0].length; }
  function aPlat(img) { return img.join('').split(''); }
  function couleursDe(img) {
    var vu = {}, out = [];
    aPlat(img).forEach(function (k) { if (k !== '.' && !vu[k]) { vu[k] = 1; out.push(k); } });
    return out;
  }

  // « Vert : D1, C2… » : les cases de chaque couleur, dans l'ordre de lecture
  function codeCases(img) {
    var par = {}, ordre = [];
    img.forEach(function (ligne, r) {
      ligne.split('').forEach(function (k, c) {
        if (k === '.') return;
        if (!par[k]) { par[k] = []; ordre.push(k); }
        par[k].push(nomCase(c, r));
      });
    });
    return ordre.map(function (k) { return { c: k, cases: par[k] }; });
  }
  function texteCases(groupe) {
    var n = COULEURS[groupe.c].nom;
    return n.charAt(0).toUpperCase() + n.slice(1) + ' : ' + groupe.cases.join(', ');
  }

  // « 2 vides, 3 rouges, 2 vides » : une ligne lue de gauche à droite
  function codeLignes(img) {
    return img.map(function (ligne) {
      var suites = [], i = 0;
      while (i < ligne.length) {
        var j = i;
        while (j < ligne.length && ligne.charAt(j) === ligne.charAt(i)) j++;
        suites.push({ n: j - i, c: ligne.charAt(i) });
        i = j;
      }
      return suites;
    });
  }
  function texteSuite(s) {
    if (s.c === '.') return s.n + (s.n > 1 ? ' vides' : ' vide');
    return s.n + ' ' + (s.n > 1 ? COULEURS[s.c].plur : COULEURS[s.c].nom);
  }
  function texteLigne(suites) { return suites.map(texteSuite).join(', '); }

  // La dictée : case par case, ou par morceaux de ligne (« Ligne 2 : de C à H en orange »)
  function dictee(img, parMorceaux) {
    var out = [];
    img.forEach(function (ligne, r) {
      var c = 0;
      while (c < ligne.length) {
        var k = ligne.charAt(c), d = c;
        if (k === '.') { c++; continue; }
        if (parMorceaux) while (d + 1 < ligne.length && ligne.charAt(d + 1) === k) d++;
        var cases = [];
        for (var x = c; x <= d; x++) cases.push(r * ligne.length + x);
        out.push({
          c: k, cases: cases,
          texte: d > c ? 'Ligne ' + (r + 1) + ' : de ' + LETTRES.charAt(c) + ' à ' + LETTRES.charAt(d) + ' en ' + COULEURS[k].nom
            : nomCase(c, r) + ' en ' + COULEURS[k].nom,
          voix: d > c ? 'Ligne ' + (r + 1) + ', de ' + LETTRES.charAt(c) + ', à ' + LETTRES.charAt(d) + ', en ' + COULEURS[k].nom
            : LETTRES.charAt(c) + ', ' + (r + 1) + ', en ' + COULEURS[k].nom
        });
        c = d + 1;
      }
    });
    return out;
  }

  function agrandir(img) {
    var out = [];
    img.forEach(function (ligne) {
      var l = ligne.split('').map(function (k) { return k + k; }).join('');
      out.push(l, l);
    });
    return out;
  }
  // pose la figure dans une grille vide, son coin en haut à gauche en (c, r)
  function poser(figure, cols, rows, c, r) {
    var out = [];
    for (var y = 0; y < rows; y++) {
      var l = '';
      for (var x = 0; x < cols; x++) {
        var fy = y - r, fx = x - c;
        l += (fy >= 0 && fy < figure.length && fx >= 0 && fx < figure[0].length) ? figure[fy].charAt(fx) : '.';
      }
      out.push(l);
    }
    return out;
  }
  // l'image entière à partir de sa moitié (ou de son quart) : 'V' axe vertical, 'H' horizontal, 'VH' les deux
  function miroir(c, r, cols, rows, axe) {
    return { c: axe.indexOf('V') >= 0 && c >= cols / 2 ? cols - 1 - c : c, r: axe.indexOf('H') >= 0 && r >= rows / 2 ? rows - 1 - r : r };
  }
  // la plus petite période d'une ligne de frise
  function periode(ligne) {
    for (var p = 1; p <= ligne.length; p++) {
      var ok = true;
      for (var i = p; i < ligne.length && ok; i++) if (ligne.charAt(i) !== ligne.charAt(i - p)) ok = false;
      if (ok) return p;
    }
    return ligne.length;
  }
  // quatre réponses pour « quel est le nom de cette case ? » : la bonne, l'inversée, une voisine de colonne, une voisine de ligne
  function choixNom(c, r, cols, rows) {
    var bon = nomCase(c, r), out = [bon];
    function ajoute(x, y) { var n = nomCase(x, y); if (x >= 0 && y >= 0 && x < cols && y < rows && out.indexOf(n) < 0) out.push(n); }
    ajoute(r, c);
    ajoute((c + 1) % cols, r); ajoute(c, (r + 1) % rows);
    ajoute((c + cols - 1) % cols, r); ajoute(c, (r + rows - 1) % rows); ajoute((c + 2) % cols, (r + 2) % rows);
    out = out.slice(0, 4);
    var dec = (c * 3 + r * 5) % 4;                       // un ordre qui change d'une case à l'autre, sans hasard
    return out.slice(dec).concat(out.slice(0, dec));
  }

  var I = {
    soleil: ['BJJB', 'JJJJ', 'JJJJ', 'BJJB'],
    maison: ['.RR.', 'RRRR', 'JJJJ', 'JBBJ'],
    frise1: ['RJRJRJ', 'JRJRJR'],
    fleur: ['..R..', '.RJR.', '..R..', '..V..', '.VV..'],
    pommier: ['.VVV.', 'VRVRV', 'VVVVV', '.RVR.', '..M..'],
    papillon1: ['TT..TT', 'TOTTOT', '.TNNT.', 'TOTTOT', 'TT..TT'],
    frise2: ['RRJRRJ', 'BVBVBV', 'JBVJBV'],
    poisson: ['O..OO.', 'OOOONO', '.OJJOO', 'OOOOOO', 'O..OO.'],
    nuit: ['BJBBBB', 'BBBBWW', 'BBJBWB', 'JBBBBJ', 'BBBJBB', 'BJBBBJ'],
    papillon2: ['N....N', 'PP..PP', 'PJPPJP', '.PNNP.', 'PBPPBP', 'PP..PP'],
    fusee: ['..RR..', '.RRRR.', '.WBBW.', '.WWWW.', 'RWWWWR', 'R.JJ.R'],
    frise3: ['RJBRJB', 'JBRJBR', 'BRJBRJ', 'RJBRJB'],

    chat: ['G....G', 'GG..GG', 'GGGGGG', 'GVGGVG', 'GGPPGG', '.GGGG.'],
    cerises: ['...V..', '..V.V.', '.V...V', 'RR..RR', 'RR..RR', '......'],
    champignon: ['..RRR..', '.RWRRR.', 'RRRRWRR', 'RWRRRRR', '..SSS..', '..SSS..', '.SSSSS.'],
    matou: ['G......G', 'GG....GG', 'GGGGGGGG', 'GVGGGGVG', 'GGGPPGGG', 'GGWWWWGG', '.GGGGGG.', '..GGGG..'],
    reflet: ['.....JJ.', '..W..JJ.', '.WGW....', 'GGGGGVVV', 'GGGGGVVV', '.WGW....', '..W..JJ.', '.....JJ.'],
    barque: ['.R..', '.RR.', 'BBBB', '.BB.'],
    poissonFig: ['O.OO', 'OOON', 'O.OO'],
    poussin: ['......', '..JJ..', '.JNJO.', '.JJJ..', 'JJJJ..', '.O.O..'],
    voilier: ['....N...', '...WN...', '..WWN...', '.WWWN...', '....N...', 'RRRRRRRR', '.RRRRRR.', '........'],
    fuseeG: ['....RR....', '...RRRR...', '...WWWW...', '...WBBW...', '...WBBW...', '...WWWW...', '..RWWWWR..', '.RRWWWWRR.', '.R.OJJO.R.', '....JJ....'],
    rosace: ['..TTTT..', '.TOOOOT.', 'TOJOOJOT', 'TOOJJOOT', 'TOOJJOOT', 'TOJOOJOT', '.TOOOOT.', '..TTTT..'],
    arbre: ['..V..', '.VVV.', 'VVRVV', '..M..', '.MMM.'],
    avion: ['.B.', 'BBB', '.B.', 'CBC'],
    gateau: ['...J..J...', '...R..R...', '..PPPPPP..', '..PWPPWP..', '.MMMMMMMM.', '.WWWWWWWW.', '.MMMMMMMM.', 'SSSSSSSSSS'],
    village: ['CCCCCCCCCJJC', 'CCCCCCCCCJJC', 'CCCRRCCCCCCC', 'CCRRRRCCCCCC', 'CRRRRRRCCVVC', 'RRRRRRRRVVVV',
      'CSSSSSSCVVVV', 'CSBBSSSCCVVC', 'CSBBSMMCCMMC', 'CSSSSMMCCMMC', 'VVVVVVVVVVVV', 'VVVVVVVVVVVV']
  };

  var ETAPES = {
    4: [
      { id: 'soleil', type: 'copie', titre: 'Le soleil', image: I.soleil, fin: 'Un beau soleil dans le ciel bleu !' },
      { id: 'maison', type: 'copie', titre: 'La maison', image: I.maison, fin: 'Une maison au toit rouge !' },
      { id: 'frise1', type: 'suite', titre: 'La frise', image: I.frise1, donne: 3, fin: 'Rouge, jaune, rouge, jaune : le motif est fini !' },
      { id: 'fleur', type: 'copie', titre: 'La fleur', image: I.fleur, fin: 'Une jolie fleur !' },
      { id: 'pommier', type: 'compter', titre: 'Le pommier', image: I.pommier, couleur: 'R', choix: [3, 4, 5], fin: 'Quatre pommes rouges dans le pommier !' },
      { id: 'papillon1', type: 'sym', titre: 'Le papillon', image: I.papillon1, axe: 'V', fin: 'Les deux ailes sont pareilles !' },
      { id: 'frise2', type: 'suite', titre: 'Les trois frises', image: I.frise2, donne: 4, fin: 'Trois motifs terminés !' },
      { id: 'poisson', type: 'copie', titre: 'Le poisson', image: I.poisson, fin: 'Un poisson orange !' },
      { id: 'nuit', type: 'compter', titre: 'Les étoiles', image: I.nuit, couleur: 'J', choix: [6, 7, 8], fin: 'Sept étoiles jaunes dans la nuit !' },
      { id: 'papillon2', type: 'sym', titre: 'Le grand papillon', image: I.papillon2, axe: 'V', fin: 'Un papillon tout rose !' },
      { id: 'fusee', type: 'copie', titre: 'La fusée', image: I.fusee, fin: 'La fusée est prête à décoller !' },
      { id: 'frise3', type: 'suite', titre: 'Le tapis', image: I.frise3, donne: 4, fin: 'Un tapis à rayures penchées !' }
    ],
    7: [
      { id: 'chasse', type: 'chasse', titre: 'Le nom des cases', image: I.chat,
        questions: [{ t: 'touche', c: 'B1' }, { t: 'touche', c: 'E4' }, { t: 'nom', c: 'C5' }, { t: 'touche', c: 'A6' }, { t: 'nom', c: 'F2' }, { t: 'nom', c: 'B4' }],
        fin: 'Tu sais nommer une case : la lettre de la colonne, puis le nombre de la ligne.' },
      { id: 'cerises', type: 'codeCases', titre: 'Le dessin codé', image: I.cerises, fin: 'Deux cerises !' },
      { id: 'champignon', type: 'codeLignes', titre: 'Ligne par ligne', image: I.champignon, fin: 'Un champignon à pois !' },
      { id: 'matou', type: 'sym', titre: 'Le miroir', image: I.matou, axe: 'V', fin: 'Le chat est entier : ses deux moitiés se répondent.' },
      { id: 'reflet', type: 'sym', titre: 'Le reflet dans l’eau', image: I.reflet, axe: 'H', fin: 'La colline se reflète dans le lac.' },
      { id: 'barque', type: 'agrandir', titre: 'Deux fois plus grand', petit: I.barque, fin: 'Le même bateau, deux fois plus grand !' },
      { id: 'glisse1', type: 'translation', titre: 'Le poisson glisse', figure: I.poissonFig, cols: 10, rows: 6, de: [0, 1], dx: 5, dy: 0, fin: 'Le poisson a glissé de 5 cases sans changer de forme.' },
      { id: 'poussin', type: 'dictee', titre: 'La dictée de cases', image: I.poussin, fin: 'Un poussin !' },
      { id: 'voilier', type: 'codeCases', titre: 'Le grand dessin codé', image: I.voilier, fin: 'Un voilier !' },
      { id: 'fuseeG', type: 'codeLignes', titre: 'La fusée codée', image: I.fuseeG, fin: 'Décollage !' },
      { id: 'rosace', type: 'sym', titre: 'Deux miroirs', image: I.rosace, axe: 'VH', fin: 'Un quart suffit : les deux axes font le reste.' },
      { id: 'arbre', type: 'agrandir', titre: 'Le grand pommier', petit: I.arbre, fin: 'Chaque case est devenue un carré de 4 cases.' },
      { id: 'glisse2', type: 'translation', titre: 'L’avion vole', figure: I.avion, cols: 10, rows: 8, de: [1, 0], dx: 5, dy: 3, fin: 'L’avion a glissé de 5 cases vers la droite et de 3 vers le bas.' },
      { id: 'gateau', type: 'dictee', titre: 'La grande dictée', image: I.gateau, morceaux: true, fin: 'Un gâteau d’anniversaire avec ses deux bougies !' },
      { id: 'village', type: 'codeLignes', titre: 'Le chef-d’œuvre', image: I.village, fin: 'Une maison, un arbre, le soleil : ton chef-d’œuvre !' }
    ]
  };

  // l'image terminée d'une étape (celle que l'on accroche au mur)
  function imageFinale(e) {
    if (e.type === 'agrandir') return agrandir(e.petit);
    if (e.type === 'translation') return poser(e.figure, e.cols, e.rows, e.de[0] + e.dx, e.de[1] + e.dy);
    return e.image;
  }

  var Modeles = {
    COULEURS: COULEURS, LETTRES: LETTRES, IMAGES: I, ETAPES: ETAPES,
    nomCase: nomCase, largeur: largeur, aPlat: aPlat, couleursDe: couleursDe,
    codeCases: codeCases, texteCases: texteCases, codeLignes: codeLignes, texteSuite: texteSuite, texteLigne: texteLigne,
    dictee: dictee, agrandir: agrandir, poser: poser, miroir: miroir, periode: periode, choixNom: choixNom, imageFinale: imageFinale
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = Modeles;
  else racine.Modeles = Modeles;
})(typeof window !== 'undefined' ? window : this);
