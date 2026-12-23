/* Le robot explorateur : les niveaux et la règle du jeu.
 * Ce fichier sert à la page (window.Robot) et au script de vérification (node verifier.js).
 *
 * Grille : « . » sol, « # » rocher, « o » trou, « * » cristal à ramasser, « B » la fusée (l'arrivée),
 *          « ^ > v < » départ du robot et sa direction.
 * Blocs  : A avancer, G tourner à gauche, D tourner à droite, P ramasser,
 *          R répéter n fois, S « si obstacle » (rocher, trou ou bord de l'île juste devant), F appeler la fonction.
 * Écriture courte d'un programme : « 3(AP) » répète 3 fois avancer-ramasser ; « ?(D) » tourne à droite si obstacle ; « F ».
 * max    : nombre de blocs disponibles (ceux de la fonction comptent). À 7 ans, c'est lui qui oblige à trouver la boucle.
 * bogue  : un programme faux, déjà posé, à réparer.
 * Rien ne doit être caché à l'écran : la fusée est haute, on ne met ni cristal, ni départ, ni chemin juste derrière elle
 *          (la case x-1, y-1) ; verifier.js le contrôle avec les formes ci-dessous.
 * Gagné dès que tous les cristaux sont ramassés et que le robot est sur la fusée (s'il y en a une).
 */
(function (racine) {
  'use strict';

  var DIRS = [[0, -1], [1, 0], [0, 1], [-1, 0]];          // nord, est, sud, ouest
  var DEPARTS = { '^': 0, '>': 1, 'v': 2, '<': 3 };

  var NIVEAUX = {
    4: [
      { g: ['...', '>.B', '...'], cmd: 'A', max: 3, sol: 'AA', titre: 'Va à la fusée',
        dit: 'Boulon veut aller à sa fusée. Pose deux flèches, puis appuie sur le gros bouton vert.' },
      { g: ['....', '>..B', '....'], cmd: 'A', max: 4, sol: 'AAA', titre: 'Plus loin',
        dit: 'La fusée est plus loin. Combien de flèches faut-il ?' },
      { g: ['...', '>.*', '...'], cmd: 'AP', max: 4, sol: 'AAP', titre: 'Le cristal',
        dit: 'Un cristal ! Avance jusqu’au cristal, puis ramasse-le avec la pince.' },
      { g: ['...', '>*B', '...'], cmd: 'AP', max: 4, sol: 'APA', titre: 'Cristal et fusée',
        dit: 'Ramasse le cristal, puis va à la fusée.' },
      { g: ['....', '>*.*', '....'], cmd: 'AP', max: 6, sol: 'APAAP', titre: 'Deux cristaux',
        dit: 'Il y a deux cristaux à ramasser.' },
      { g: ['#B.', '>..', '...'], cmd: 'AG', max: 4, sol: 'AGA', titre: 'On tourne',
        dit: 'La fusée est sur le côté. Avance, puis tourne avec la flèche ronde.' },
      { g: ['..v', '.#.', '.B.'], cmd: 'AD', max: 5, sol: 'AADA', titre: 'De l’autre côté',
        dit: 'Cette fois, il faut tourner de l’autre côté.' },
      { g: ['..B', '.#.', '>..'], cmd: 'AGD', max: 6, sol: 'AAGAA', titre: 'Le rocher',
        dit: 'Attention au rocher ! Trouve le chemin jusqu’à la fusée.' },
      { g: ['..v', '.#.', '.B*'], cmd: 'AGDP', max: 6, sol: 'AAPDA', titre: 'Cristal au coin',
        dit: 'Ramasse le cristal, puis tourne vers la fusée.' },
      { g: ['..v', '..o', '.B.'], cmd: 'AGD', max: 6, sol: 'DAGAA', titre: 'Le trou',
        dit: 'Attention au trou ! Il faut passer à côté.' },
      { g: ['*.B', '^#.', '...'], cmd: 'AGDP', max: 6, sol: 'APDAA', titre: 'Tout droit d’abord',
        dit: 'Le cristal est juste devant. Ensuite, direction la fusée !' },
      { g: ['*.B', '.#.', '^..'], cmd: 'AGDP', max: 6, sol: 'AAPDAA', titre: 'La grande mission',
        dit: 'Dernière mission ! Le cristal est tout là-haut, et la fusée juste après.' }
    ],
    7: [
      { g: ['..v', '.*.', 'B.#'], cmd: 'AGDP', max: 8, sol: 'ADAPGADA', titre: 'Premier programme',
        mot: 'Ramasse le cristal, puis rejoins la fusée. Pose tes blocs dans l’ordre, puis appuie sur Partir.',
        aide: 'Boulon tourne sur place : « à droite » et « à gauche », c’est de son point de vue à lui.' },
      { g: ['..#....', '>.....B', '....#..'], cmd: 'AGDPR', max: 2, sol: '6(A)', titre: 'La boucle',
        mot: 'La fusée est loin et tu n’as que 2 blocs. Essaie le bloc « répète » !',
        aide: 'Mets « avance » dans la boîte « répète », puis règle le nombre de fois avec + et −. Pour continuer après la boîte, touche la case « + » en pointillé.' },
      { g: ['.#....', '>****B', '....#.'], cmd: 'AGDPR', max: 4, sol: '4(AP)A', titre: 'La moisson',
        mot: 'Avance, ramasse, avance, ramasse… Qu’est-ce qui se répète ?',
        aide: 'Une boîte « répète » peut contenir deux blocs : avance, puis ramasse.' },
      { g: ['..#B', '.#..', '#...', '>..#'], cmd: 'AGDPR', max: 5, sol: '3(AGAD)', titre: 'L’escalier',
        mot: 'Un escalier : c’est la même marche, trois fois.',
        aide: 'Une marche : avance, à gauche, avance, à droite. Répète-la.' },
      { g: ['......', '>..*.B', '......'], cmd: 'AGDPR', max: 5, sol: '3(A)P2(A)', bogue: '2(A)P2(A)', titre: 'Chasse au bogue',
        mot: 'Ce programme a un bogue : Boulon rate le cristal. Regarde-le partir, puis répare (tu n’as que 5 blocs).',
        aide: 'Boulon ramasse une case trop tôt. Change le nombre de la première boucle.' },
      { g: ['>.*', '.o.', '*.*'], cmd: 'AGDPR', max: 5, sol: '3(AAPD)', titre: 'Le tour du trou',
        mot: 'Trois cristaux autour du trou. Trouve ce qui se répète sur chaque côté.',
        aide: 'Un côté : avance, avance, ramasse, à droite.' },
      { g: ['>...', '###.', 'B...'], cmd: 'AGDPRS', max: 4, sol: '8(?(D)A)', titre: 'Si obstacle',
        mot: 'Nouveau bloc : « si obstacle ». Boulon regarde devant lui : rocher, trou ou vide ? Alors il fait ce qu’il y a dans la boîte.',
        aide: 'Dans « répète » : d’abord « si obstacle » avec « à droite » dedans, puis « avance ». Il faut 8 tours.' },
      { g: ['##v', '**.', '.#.', '..*'], cmd: 'AGDPRS', max: 5, sol: '8(?(D)AP)', titre: 'Le grand virage',
        mot: 'Les virages ne sont pas à la même distance. Laisse Boulon décider tout seul quand tourner !',
        aide: 'Ramasser sur une case vide ne gêne pas : mets « ramasse » dans la boucle, après « avance ».' },
      { g: ['..*.*', '.#...', '>.*.#'], cmd: 'AGDPRF', max: 8, sol: 'FGFDF', fn: 'AAP', titre: 'Ma fonction',
        mot: 'Nouveau : la fonction. Range dedans les blocs qui reviennent souvent, puis appelle-la avec le bloc étoile.',
        aide: 'Dans la fonction : avance, avance, ramasse. Dans le programme : étoile, à gauche, étoile, à droite, étoile.' },
      { g: ['..#v', '.#..', '#..#', 'B.#.'], cmd: 'AGDPR', max: 5, sol: '3(ADAG)', bogue: '3(ADAD)', titre: 'Le bogue de l’escalier',
        mot: 'Encore un bogue ! Boulon se cogne. Trouve le bloc qui ne va pas et remplace-le.',
        aide: 'Touche le mauvais bloc pour l’enlever, puis touche le bon bloc : il prend sa place.' },
      { g: ['*...*', '.ooo.', '.o#o.', '.ooo.', '^...*'], cmd: 'AGDPR', max: 5, sol: '3(4(A)PD)', titre: 'Boucle dans la boucle',
        mot: 'Le tour est grand et tu n’as que 5 blocs. Une boîte « répète » peut en contenir une autre…',
        aide: 'Grande boucle 3 fois : [ petite boucle 4 fois : avance ], ramasse, à droite.' },
      { g: ['*..', '.#.', '*.*', '##.', '>.*'], cmd: 'AGDPRF', max: 9, sol: '2(FG)FDF', fn: '2(A)P', titre: 'La grande expédition',
        mot: 'Dernière mission : quatre cristaux et seulement 9 blocs. Il te faut une fonction… et une boucle.',
        aide: 'Fonction : répète 2 fois avance, puis ramasse. Programme : répète 2 fois [étoile, à gauche], puis étoile, à droite, étoile.' }
    ]
  };

  function lire(niv) {
    var cases = [], cristaux = [], depart = null, base = null;
    niv.g.forEach(function (ligne, y) {
      var r = [];
      for (var x = 0; x < ligne.length; x++) {
        var c = ligne[x];
        if (c in DEPARTS) { depart = { x: x, y: y, d: DEPARTS[c] }; c = '.'; }
        if (c === '*') cristaux.push({ x: x, y: y });
        if (c === 'B') base = { x: x, y: y };
        r.push(c);
      }
      cases.push(r);
    });
    return { l: niv.g[0].length, h: niv.g.length, cases: cases, cristaux: cristaux, depart: depart, base: base };
  }

  var numero = 0;
  function id() { return ++numero; }

  // « 3(AP)G?(D)F » -> arbre de blocs { id, t, n, c }
  function analyser(texte) {
    var i = 0; texte = texte || '';
    function suite() {
      var s = [];
      while (i < texte.length && texte[i] !== ')') {
        var c = texte[i];
        if (c >= '0' && c <= '9') {
          var n = '';
          while (texte[i] >= '0' && texte[i] <= '9') n += texte[i++];
          i++; var enf = suite(); i++;
          s.push({ id: id(), t: 'R', n: +n, c: enf });
        } else if (c === '?') {
          i += 2; var e = suite(); i++;
          s.push({ id: id(), t: 'S', c: e });
        } else { i++; s.push({ id: id(), t: c }); }
      }
      return s;
    }
    return suite();
  }
  function ecrire(s) {
    return s.map(function (n) { return n.t === 'R' ? n.n + '(' + ecrire(n.c) + ')' : n.t === 'S' ? '?(' + ecrire(n.c) + ')' : n.t; }).join('');
  }
  function compter(s) { return s.reduce(function (t, n) { return t + 1 + (n.c ? compter(n.c) : 0); }, 0); }

  function libre(m, x, y) { return x >= 0 && y >= 0 && x < m.l && y < m.h && m.cases[y][x] !== '#' && m.cases[y][x] !== 'o'; }

  // Déroule le programme et rend la liste des pas (pour l'animation) et la fin :
  // « gagne », « bute » (rocher), « vide » (trou ou bord), « cristaux » (il en reste), « base » (pas arrivé), « rien », « long ».
  function executer(m, main, fn, limite) {
    if (!m.cases) m = lire(m);
    var e = { x: m.depart.x, y: m.depart.y, d: m.depart.d };
    var pris = m.cristaux.map(function () { return false; }), reste = m.cristaux.length;
    var pas = [], fin = null;
    limite = limite || 400;
    function gagne() { return reste === 0 && (!m.base || (e.x === m.base.x && e.y === m.base.y)); }
    function note(n, via, type, plus) {
      var p = { n: n.id, via: via, type: type, x: e.x, y: e.y, d: e.d };
      if (plus) for (var k in plus) p[k] = plus[k];
      pas.push(p);
      if (pas.length >= limite && !fin) fin = 'long';
    }
    function faire(s, via, prof) {
      for (var i = 0; i < s.length && !fin; i++) {
        var n = s[i], nx = e.x + DIRS[e.d][0], ny = e.y + DIRS[e.d][1];
        if (n.t === 'A') {
          if (libre(m, nx, ny)) { e.x = nx; e.y = ny; note(n, via, 'A'); }
          else {
            var roc = nx >= 0 && ny >= 0 && nx < m.l && ny < m.h && m.cases[ny][nx] === '#';
            note(n, via, roc ? 'bute' : 'vide', { cx: nx, cy: ny }); fin = roc ? 'bute' : 'vide';
          }
        } else if (n.t === 'G') { e.d = (e.d + 3) % 4; note(n, via, 'G'); }
        else if (n.t === 'D') { e.d = (e.d + 1) % 4; note(n, via, 'D'); }
        else if (n.t === 'P') {
          var k = -1;
          m.cristaux.forEach(function (c, j) { if (!pris[j] && c.x === e.x && c.y === e.y) k = j; });
          if (k >= 0) { pris[k] = true; reste--; }
          note(n, via, 'P', { k: k });
        } else if (n.t === 'R') {
          for (var j = 0; j < n.n && !fin; j++) { note(n, via, 'R', { tour: j + 1 }); if (!fin) faire(n.c, via, prof); }
        } else if (n.t === 'S') {
          var bloque = !libre(m, nx, ny);
          note(n, via, 'S', { vrai: bloque, cx: nx, cy: ny });
          if (bloque && !fin) faire(n.c, via, prof);
        } else if (n.t === 'F') {
          if (prof < 1) { note(n, via, 'F'); if (!fin) faire(fn || [], n.id, prof + 1); }
        }
        if (!fin && gagne()) fin = 'gagne';
      }
    }
    faire(main, 0, 0);
    if (!fin) fin = !main.length ? 'rien' : reste > 0 ? 'cristaux' : 'base';
    return { fin: fin, pas: pas, etat: e, pris: pris, reste: reste };
  }

  // Le plus court programme sans boucle, ni « si », ni fonction (parcours en largeur). Rend sa longueur, ou -1.
  function plusCourt(m, cmd) {
    if (!m.cases) m = lire(m);
    cmd = cmd || 'AGDP';
    var tout = (1 << m.cristaux.length) - 1;
    function cle(s) { return s.x + ',' + s.y + ',' + s.d + ',' + s.m; }
    function fini(s) { return s.m === tout && (!m.base || (s.x === m.base.x && s.y === m.base.y)); }
    var d0 = { x: m.depart.x, y: m.depart.y, d: m.depart.d, m: 0, n: 0, p: '' }, file = [d0], vus = {};
    vus[cle(d0)] = 1;
    while (file.length) {
      var s = file.shift();
      if (fini(s)) return { n: s.n, p: s.p };
      var suivants = [];
      if (cmd.indexOf('A') >= 0) { var nx = s.x + DIRS[s.d][0], ny = s.y + DIRS[s.d][1]; if (libre(m, nx, ny)) suivants.push({ x: nx, y: ny, d: s.d, m: s.m, c: 'A' }); }
      if (cmd.indexOf('G') >= 0) suivants.push({ x: s.x, y: s.y, d: (s.d + 3) % 4, m: s.m, c: 'G' });
      if (cmd.indexOf('D') >= 0) suivants.push({ x: s.x, y: s.y, d: (s.d + 1) % 4, m: s.m, c: 'D' });
      if (cmd.indexOf('P') >= 0) m.cristaux.forEach(function (c, j) { if (c.x === s.x && c.y === s.y && !(s.m & (1 << j))) suivants.push({ x: s.x, y: s.y, d: s.d, m: s.m | (1 << j), c: 'P' }); });
      suivants.forEach(function (t) { t.n = s.n + 1; t.p = s.p + t.c; if (!vus[cle(t)]) { vus[cle(t)] = 1; file.push(t); } });
    }
    return { n: -1, p: '' };
  }

  // Ce que chaque chose occupe à l'écran, en largeurs de dalle autour du centre de sa case : [gauche, droite, haut, bas].
  // dessin.js s'en sert pour rendre translucide ce qui passerait devant Boulon ou un cristal ; verifier.js pour
  // prouver qu'aucune mission ne cache un cristal, le départ, le robot ou une case du chemin.
  var FORMES = {
    fusee: [[-0.25, 0.25, -0.4, 0.02], [-0.17, 0.17, -1.0, -0.4]],
    rocher: [[-0.33, 0.13, -0.47, 0.06], [0, 0.31, -0.16, 0.12]],
    cristal: [[-0.17, 0.17, -0.64, -0.08]],
    robot: [[-0.2, 0.2, -0.5, 0], [-0.25, 0.25, -0.97, -0.45]],
    coeur: [[-0.2, 0.05, -0.4, 0]],          // le cœur d'un rocher : ce qu'il faut en voir pour le reconnaître
    dalle: [[-0.12, 0.12, -0.06, 0.06]]
  };
  // L'objet posé en (ox, oy) est-il devant la cible posée en (cx, cy), et la recouvre-t-il ?
  function recouvre(type, ox, oy, cible, cx, cy) {
    if (ox + oy <= cx + cy + 0.01) return false;
    var dx = ((ox - oy) - (cx - cy)) / 2, dy = ((ox + oy) - (cx + cy)) / 4, M = 0.04;
    return FORMES[type].some(function (a) {
      return FORMES[cible].some(function (b) { return a[0] + dx < b[1] - M && b[0] < a[1] + dx - M && a[2] + dy < b[3] - M && b[2] < a[3] + dy - M; });
    });
  }
  // Ce qui cache la cible dans ce monde : la liste des rochers et de la fusée passés devant elle.
  function cachePar(m, cible, cx, cy) {
    var r = [];
    for (var y = 0; y < m.h; y++) for (var x = 0; x < m.l; x++) if (m.cases[y][x] === '#' && recouvre('rocher', x, y, cible, cx, cy)) r.push('rocher ' + x + ',' + y);
    if (m.base && recouvre('fusee', m.base.x, m.base.y, cible, cx, cy)) r.push('fusée');
    return r;
  }

  var Robot = { NIVEAUX: NIVEAUX, DIRS: DIRS, lire: lire, analyser: analyser, ecrire: ecrire, compter: compter,
    executer: executer, plusCourt: plusCourt, libre: libre, id: id, FORMES: FORMES, recouvre: recouvre, cachePar: cachePar };
  if (typeof module !== 'undefined' && module.exports) module.exports = Robot;
  else racine.Robot = Robot;
})(typeof window !== 'undefined' ? window : this);
