// L'atelier des mosaïques : les couleurs, les images et les étapes des deux âges.
// Une image est une liste de lignes ; chaque lettre est un carreau ('.' = case vide).
// Chaque étape est tirée au sort à chaque partie (couleurs, sens, cases à compter, questions, glissement) : voir tirer.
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
  // la case donnée dont (c, r) est le reflet : 'V' axe vertical (debout), 'H' axe horizontal (couché), 'VH' les deux.
  // cote dit quelle moitié est donnée : { v: 0 gauche | 1 droite, h: 0 haut | 1 bas } (gauche et haut par défaut)
  function miroir(c, r, cols, rows, axe, cote) {
    var v = cote && cote.v ? 1 : 0, h = cote && cote.h ? 1 : 0;
    return { c: axe.indexOf('V') >= 0 && (c >= cols / 2) !== !!v ? cols - 1 - c : c, r: axe.indexOf('H') >= 0 && (r >= rows / 2) !== !!h ? rows - 1 - r : r };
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

  // Chaque étape est tirée au sort à chaque partie (voir tirer) :
  //   teintes  : les couleurs possibles d'une lettre de l'image (elles ne doivent jamais se confondre avec une autre couleur de l'image)
  //   retourne : l'image peut être retournée gauche-droite
  //   seme     : (compter) entre min et max cases de la couleur à compter, semées au hasard sur les cases « sur »
  //   glisse   : (translation) 'h' = glissement de côté seulement, 'hv' = de côté et en hauteur ; départ et glissement tirés au sort
  //   chasse   : les questions sont tirées au sort ; sym : la moitié donnée aussi
  // Dans « fin » : {R} nom de la couleur que R est devenue, {Rf} au féminin, {Rs} au pluriel, {n} le nombre compté, {glisse} le glissement.
  var ETAPES = {
    4: [
      { id: 'soleil', type: 'copie', titre: 'Le soleil', image: I.soleil, teintes: { B: ['B', 'C', 'T'] }, fin: 'Un beau soleil dans un ciel {B} ! Tu as regardé le modèle case par case.' },
      { id: 'maison', type: 'copie', titre: 'La maison', image: I.maison, teintes: { R: ['R', 'O', 'T'] }, fin: 'Une maison au toit {R} ! Le toit est en haut, la porte est en bas.' },
      { id: 'frise1', type: 'suite', titre: 'La frise', image: I.frise1, donne: 3, teintes: { R: ['R', 'B', 'T', 'V'], J: ['J', 'O', 'P', 'C'] }, fin: '{R}, {J}, {R}, {J} : un motif, c’est ce qui se répète.' },
      { id: 'fleur', type: 'copie', titre: 'La fleur', image: I.fleur, retourne: true, teintes: { R: ['R', 'P', 'T', 'O'] }, fin: 'Une jolie fleur {Rf} ! Les cases vides comptent aussi.' },
      { id: 'pommier', type: 'compter', titre: 'Le pommier', image: I.pommier, couleur: 'R', seme: { sur: 'V', min: 3, max: 6 }, fin: '{n} pommes ! Le dernier nombre que tu dis, c’est le nombre de pommes.' },
      { id: 'papillon1', type: 'sym', titre: 'Le papillon', image: I.papillon1, axe: 'V', teintes: { T: ['T', 'B', 'P'], O: ['O', 'J'] }, fin: 'Les deux ailes sont pareilles, comme dans un miroir !' },
      { id: 'frise2', type: 'suite', titre: 'Les trois frises', image: I.frise2, donne: 4, retourne: true, teintes: { R: ['R', 'T', 'P'] }, fin: 'Trois motifs terminés ! Pour continuer, on regarde ce qui se répète.' },
      { id: 'poisson', type: 'copie', titre: 'Le poisson', image: I.poisson, retourne: true, teintes: { O: ['O', 'R', 'P'] }, fin: 'Un poisson {O} ! Ligne après ligne, tu as tout recopié.' },
      { id: 'nuit', type: 'compter', titre: 'Les étoiles', image: I.nuit, couleur: 'J', seme: { sur: 'B', min: 5, max: 9 }, fin: '{n} étoiles ! Pour bien compter, on touche chaque étoile une seule fois.' },
      { id: 'papillon2', type: 'sym', titre: 'Le grand papillon', image: I.papillon2, axe: 'V', teintes: { P: ['P', 'T', 'O'] }, fin: 'Un papillon tout {P} ! De chaque côté du trait, c’est pareil.' },
      { id: 'fusee', type: 'copie', titre: 'La fusée', image: I.fusee, teintes: { R: ['R', 'O', 'T', 'V'] }, fin: 'La fusée est prête à décoller ! Tu sais copier un grand modèle.' },
      { id: 'frise3', type: 'suite', titre: 'Le tapis', image: I.frise3, donne: 4, retourne: true, teintes: { R: ['R', 'T', 'P'], B: ['B', 'V', 'C'] }, fin: 'Un tapis à rayures penchées : à chaque ligne, le motif se décale d’une case.' }
    ],
    7: [
      { id: 'chasse', type: 'chasse', titre: 'Le nom des cases', image: I.chat, teintes: { G: ['G', 'O', 'M'] },
        questions: [{ t: 'touche', c: 'B1' }, { t: 'touche', c: 'E4' }, { t: 'nom', c: 'C5' }, { t: 'touche', c: 'A6' }, { t: 'nom', c: 'F2' }, { t: 'nom', c: 'B4' }],
        fin: 'Tu sais nommer une case : la lettre de la colonne, puis le nombre de la ligne.' },
      { id: 'cerises', type: 'codeCases', titre: 'Le dessin codé', image: I.cerises, retourne: true, fin: 'Deux cerises ! D4, c’est la colonne D et la ligne 4.' },
      { id: 'champignon', type: 'codeLignes', titre: 'Ligne par ligne', image: I.champignon, retourne: true, teintes: { R: ['R', 'O', 'T'] }, fin: 'Un champignon à pois ! Un code ligne par ligne se lit de gauche à droite.' },
      { id: 'matou', type: 'sym', titre: 'Le miroir', image: I.matou, axe: 'V', teintes: { G: ['G', 'O', 'M'] }, fin: 'Le chat est entier : chaque case a son reflet à la même distance de l’axe.' },
      { id: 'reflet', type: 'sym', titre: 'Le reflet dans l’eau', image: I.reflet, axe: 'H', retourne: true, fin: 'La colline se reflète dans le lac : avec un axe couché, le haut et le bas se répondent.' },
      { id: 'barque', type: 'agrandir', titre: 'Deux fois plus grand', petit: I.barque, retourne: true, teintes: { R: ['R', 'O', 'J'] }, fin: 'Le même bateau, deux fois plus grand : chaque case est devenue un carré de 2 sur 2.' },
      { id: 'glisse1', type: 'translation', titre: 'Le poisson glisse', figure: I.poissonFig, cols: 10, rows: 6, de: [0, 1], dx: 5, dy: 0, glisse: 'h', teintes: { O: ['O', 'R', 'P'] }, fin: 'Le poisson a glissé de {glisse} sans changer de forme ni tourner.' },
      { id: 'poussin', type: 'dictee', titre: 'La dictée de cases', image: I.poussin, retourne: true, fin: 'Un poussin ! La lettre pour la colonne, le nombre pour la ligne.' },
      { id: 'voilier', type: 'codeCases', titre: 'Le grand dessin codé', image: I.voilier, retourne: true, teintes: { R: ['R', 'B', 'V'] }, fin: 'Un voilier ! Avec un code, on peut dicter un dessin sans le montrer.' },
      { id: 'fuseeG', type: 'codeLignes', titre: 'La fusée codée', image: I.fuseeG, teintes: { R: ['R', 'T', 'V'] }, fin: 'Décollage ! On compte les cases dans l’ordre, de gauche à droite, sans en sauter.' },
      { id: 'rosace', type: 'sym', titre: 'Deux miroirs', image: I.rosace, axe: 'VH', teintes: { T: ['T', 'B', 'R'], O: ['O', 'P', 'C'] }, fin: 'Un quart suffit : les deux axes font le reste.' },
      { id: 'arbre', type: 'agrandir', titre: 'Le grand pommier', petit: I.arbre, teintes: { R: ['R', 'J', 'O'] }, fin: 'Deux fois plus large et deux fois plus haut : chaque case est devenue un carré de 4 cases.' },
      { id: 'glisse2', type: 'translation', titre: 'L’avion vole', figure: I.avion, cols: 10, rows: 8, de: [1, 0], dx: 5, dy: 3, glisse: 'hv', fin: 'L’avion a glissé de {glisse}.' },
      { id: 'gateau', type: 'dictee', titre: 'La grande dictée', image: I.gateau, morceaux: true, teintes: { P: ['P', 'C', 'V'] }, fin: 'Un gâteau d’anniversaire ! « De C à H » : on colorie C, H et toutes les cases entre les deux.' },
      { id: 'village', type: 'codeLignes', titre: 'Le chef-d’œuvre', image: I.village, retourne: true, fin: 'Une maison, un arbre, le soleil : ton chef-d’œuvre, tout en code !' }
    ]
  };

  // ---------- le tirage au sort d'une étape ----------
  var NOMBRES = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix'];
  function retourner(img) { return img.map(function (l) { return l.split('').reverse().join(''); }); }
  function teinter(img, table) { return img.map(function (l) { return l.replace(/[A-Z]/g, function (k) { return table[k] || k; }); }); }
  function entier(h, n) { return Math.min(n - 1, Math.floor(h() * n)); }
  function melanger(liste, h) { var o = liste.slice(), i, j, t; for (i = o.length - 1; i > 0; i--) { j = entier(h, i + 1); t = o[i]; o[i] = o[j]; o[j] = t; } return o; }
  // « 5 cases vers la droite et de 3 cases vers le bas »
  function texteGlisse(dx, dy) {
    var bouts = [];
    if (dx) bouts.push(Math.abs(dx) + (Math.abs(dx) > 1 ? ' cases' : ' case') + ' vers la ' + (dx > 0 ? 'droite' : 'gauche'));
    if (dy) bouts.push(Math.abs(dy) + (Math.abs(dy) > 1 ? ' cases' : ' case') + ' vers le ' + (dy > 0 ? 'bas' : 'haut'));
    return bouts.join(' et de ');
  }
  // tous les glissements possibles d'une figure : elle reste dans la grille, d'au moins 2 cases, sans recouvrir sa place de départ
  function glissements(e) {
    var w = e.figure[0].length, hh = e.figure.length, out = [], x, y, dx, dy;
    for (x = 0; x + w <= e.cols; x++) for (y = 0; y + hh <= e.rows; y++)
      for (dx = -e.cols; dx <= e.cols; dx++) for (dy = -e.rows; dy <= e.rows; dy++) {
        if (x + dx < 0 || x + dx + w > e.cols || y + dy < 0 || y + dy + hh > e.rows) continue;
        if (Math.abs(dx) < w && Math.abs(dy) < hh) continue;                       // elle se recouvrirait
        if (e.glisse === 'h' ? (dy !== 0 || Math.abs(dx) < 2) : (Math.abs(dx) < 2 || Math.abs(dy) < 2)) continue;
        out.push({ de: [x, y], dx: dx, dy: dy });
      }
    return out;
  }
  // une question « touche la case » ou « nomme la case » : jamais sur la diagonale (B2 se lit pareil dans les deux sens), jamais une case déjà demandée
  function questionChasse(type, cols, rows, deja, h) {
    for (var essai = 0; essai < 400; essai++) {
      var c = entier(h, cols), r = entier(h, rows), n = nomCase(c, r);
      if (c !== r && (deja.indexOf(n) < 0 || essai > 300)) return { t: type, c: n };
    }
    return { t: type, c: nomCase(1, 0) };
  }
  function texteFin(e, table, n) {
    var t = e.fin.replace(/\{([A-Z])([fs]?)\}/g, function (tout, k, forme) { var c = COULEURS[table[k] || k]; return forme === 'f' ? c.fem : forme === 's' ? c.plur : c.nom; })
      .replace('{n}', NOMBRES[n] || String(n)).replace('{glisse}', e.dx != null ? texteGlisse(e.dx, e.dy) : '');
    return t.charAt(0).toUpperCase() + t.slice(1);
  }
  // l'étape telle qu'elle sera jouée cette fois-ci. h : un hasard entre 0 et 1 (Math.random par défaut)
  function tirer(e, h) {
    h = h || Math.random;
    var t = {}, k, table = {}, n = 0;
    for (k in e) t[k] = e[k];
    if (e.teintes) for (k in e.teintes) table[k] = e.teintes[k][entier(h, e.teintes[k].length)];
    ['image', 'petit', 'figure'].forEach(function (champ) {
      if (!e[champ]) return;
      t[champ] = teinter(e[champ], table);
      if (e.retourne && champ !== 'figure') t[champ] = (t.retourne = h() < 0.5 ? 1 : 0) ? retourner(t[champ]) : t[champ];
    });
    t.retourne = t.retourne ? 1 : 0;
    if (e.type === 'sym') t.cote = { v: e.axe.indexOf('V') >= 0 && h() < 0.5 ? 1 : 0, h: e.axe.indexOf('H') >= 0 && h() < 0.5 ? 1 : 0 };
    if (e.type === 'compter') {
      var plat = aPlat(t.image).map(function (x) { return x === e.couleur ? e.seme.sur : x; }), places = [], cols = largeur(t.image);
      plat.forEach(function (x, i) { if (x === e.seme.sur) places.push(i); });
      n = e.seme.min + entier(h, e.seme.max - e.seme.min + 1);
      melanger(places, h).slice(0, n).forEach(function (i) { plat[i] = e.couleur; });
      t.image = t.image.map(function (l, r) { return plat.slice(r * cols, r * cols + cols).join(''); });
      t.nombre = n;
    }
    if (e.type === 'translation') {
      var g = glissements(e), choix = g[entier(h, g.length)];
      t.de = choix.de; t.dx = choix.dx; t.dy = choix.dy;
    }
    if (e.type === 'chasse') {
      var types = ['touche'].concat(melanger(['touche', 'touche', 'nom', 'nom', 'nom'], h)), deja = [];
      t.questions = types.map(function (ty) { var q = questionChasse(ty, largeur(t.image), t.image.length, deja, h); deja.push(q.c); return q; });
    }
    t.fin = texteFin(t, table, n);
    return t;
  }

  // l'image terminée d'une étape (celle que l'on accroche au mur)
  function imageFinale(e) {
    if (e.type === 'agrandir') return agrandir(e.petit);
    if (e.type === 'translation') return poser(e.figure, e.cols, e.rows, e.de[0] + e.dx, e.de[1] + e.dy);
    return e.image;
  }

  var Modeles = {
    COULEURS: COULEURS, LETTRES: LETTRES, IMAGES: I, ETAPES: ETAPES,
    nomCase: nomCase, largeur: largeur, aPlat: aPlat, couleursDe: couleursDe,
    codeCases: codeCases, texteCases: texteCases, codeLignes: codeLignes, texteSuite: texteSuite, texteLigne: texteLigne, NOMBRES: NOMBRES,
    tirer: tirer, retourner: retourner, teinter: teinter, texteGlisse: texteGlisse, glissements: glissements, questionChasse: questionChasse, melanger: melanger,
    dictee: dictee, agrandir: agrandir, poser: poser, miroir: miroir, periode: periode, choixNom: choixNom, imageFinale: imageFinale
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = Modeles;
  else racine.Modeles = Modeles;
})(typeof window !== 'undefined' ? window : this);
