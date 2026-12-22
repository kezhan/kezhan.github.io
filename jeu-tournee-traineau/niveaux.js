/* La tournée du traîneau : les tableaux et la règle du jeu.
 * Ce fichier sert à la page (window.Tournee) et au script de vérification (node verifier-niveaux.js).
 *
 * Grille : « . » neige, « M » maison à livrer, « # » sapin, « @ » bonhomme de neige (obstacles),
 *          « ^ > v < » départ du traîneau et sa direction.
 * Ordres : A avancer, G tourner à gauche, D tourner à droite, C déposer un cadeau, R répéter.
 * Solution : écriture courte, « 3(AC) » veut dire « répéter 3 fois : avancer, déposer ».
 * max : nombre de blocs disponibles. À 7 ans, c'est lui qui oblige à se servir de « répéter ».
 */
(function (racine) {
  'use strict';

  var DIRS = [[0, -1], [1, 0], [0, 1], [-1, 0]];          // nord, est, sud, ouest
  var DEPARTS = { '^': 0, '>': 1, 'v': 2, '<': 3 };

  var NIVEAUX = {
    4: [
      { g: ['>.M'], cmd: 'AC', sol: 'AAC' },
      { g: ['>..M'], cmd: 'AC', sol: 'AAAC' },
      { g: ['>M.M'], cmd: 'AC', sol: 'ACAAC' },
      { g: ['..M', '>..'], cmd: 'AGC', sol: 'AAGAC' },
      { g: ['>..', '..M'], cmd: 'ADC', sol: 'AADAC' },
      { g: ['..M', '...', '^..'], cmd: 'AGDC', sol: 'AADAAC' },
      { g: ['..M', '>M.'], cmd: 'AGDC', sol: 'ACAGAC' },
      { g: ['..M', '...', '>M.'], cmd: 'AGDC', sol: 'ACAGAAC' },
      { g: ['.M.M', '>...'], cmd: 'AGDC', sol: 'AGACDAAC' },
      { g: ['.M.M', '....', '>M..'], cmd: 'AGDC', sol: 'ACGAACDAAC' }
    ],
    7: [
      { g: ['>.#', '..M'], cmd: 'AGDC', max: 8, sol: 'ADAGAC',
        mot: 'Contourne le sapin pour livrer la maison.' },
      { g: ['>M.@', '.#.M', '....'], cmd: 'AGDC', max: 10, sol: 'ACADAGAC',
        mot: 'Deux maisons, deux cadeaux.' },
      { g: ['#.#..#', '>....M', '.@..#.'], cmd: 'AGDCR', max: 4, sol: '5(A)C',
        mot: 'C\'est loin, et tu n\'as que 4 blocs. Essaie « répéter » !' },
      { g: ['..#...', '>MMMM.', '@...#.'], cmd: 'AGDCR', max: 4, sol: '4(AC)',
        mot: 'Avancer, déposer, avancer, déposer… Qu\'est-ce qui se répète ?' },
      { g: ['>...', '##@.', '###M'], cmd: 'AGDCR', max: 6, sol: '3(A)D2(A)C',
        mot: 'Une boucle, puis on tourne.' },
      { g: ['.##M', '.@..', '...#', '>.#.'], cmd: 'AGDCR', max: 7, sol: '3(AGAD)C',
        mot: 'Un escalier : la même marche, trois fois.' },
      { g: ['>.M', '.@.', 'M.M'], cmd: 'AGDCR', max: 6, sol: '3(AACD)',
        mot: 'Fais le tour du bonhomme de neige.' },
      { g: ['>...#M', '....#.', '......'], cmd: 'AGDCR', max: 9, sol: '3(A)D3(AAG)C',
        mot: 'Deux boucles à la suite, c\'est permis.' },
      { g: ['>.M.M', '##@#.', 'M.M..'], cmd: 'AGDCR', max: 13, par: 12, sol: '2(AAC)DAAD2(AAC)',
        mot: 'Un aller, un demi-tour, un retour.' },
      { g: ['>M..##', '..M..@', '#..M..', '##..MM', '###...'], cmd: 'AGDCR', max: 11, sol: '3(ACDAG)2(AC)',
        mot: 'La grande tournée ! Cherche ce qui se répète.' }
    ]
  };

  /* « 3(AC)D » -> [{ n: 3, corps: ['A', 'C'] }, 'D'] */
  function lireSolution(texte) {
    var s = texte.replace(/\s+/g, ''), prog = [], i = 0;
    while (i < s.length) {
      if (/\d/.test(s[i])) {
        var fin = s.indexOf(')', i);
        prog.push({ n: +s[i], corps: s.slice(i + 2, fin).split('') });
        i = fin + 1;
      } else { prog.push(s[i]); i += 1; }
    }
    return prog;
  }

  /* Un ordre compte pour un bloc, une boucle pour un bloc plus ceux qu'elle contient. */
  function compter(prog) {
    return prog.reduce(function (t, it) { return t + (typeof it === 'string' ? 1 : 1 + it.corps.length); }, 0);
  }

  function lire(niv) {
    var plan = { cols: niv.g[0].length, rows: niv.g.length, maisons: [], obstacles: {}, maisonEn: {},
      cmd: niv.cmd, sol: niv.sol, mot: niv.mot || '' };
    niv.g.forEach(function (ligne, y) {
      ligne.split('').forEach(function (c, x) {
        var cle = y * plan.cols + x;
        if (c === 'M') { plan.maisonEn[cle] = plan.maisons.length; plan.maisons.push({ x: x, y: y }); }
        else if (c === '#' || c === '@') plan.obstacles[cle] = c;
        else if (c in DEPARTS) plan.depart = { x: x, y: y, d: DEPARTS[c] };
      });
    });
    plan.par = niv.par || compter(lireSolution(niv.sol));
    plan.max = niv.max || plan.par + 2;
    return plan;
  }

  /* Le programme mis à plat : un pas par ordre exécuté, avec le chemin du bloc d'origine ([i] ou [i, j]). */
  function derouler(prog) {
    var pas = [];
    prog.forEach(function (it, i) {
      if (typeof it === 'string') { pas.push({ c: it, chemin: [i], tour: 0, total: 0 }); return; }
      for (var t = 0; t < it.n; t += 1) {
        for (var j = 0; j < it.corps.length; j += 1) pas.push({ c: it.corps[j], chemin: [i, j], tour: t + 1, total: it.n });
      }
    });
    return pas;
  }

  /* Exécute le programme. S'arrête à la première erreur, ou dès que la dernière maison est livrée.
   * issue : 'gagne', 'reste' (programme fini, il manque des maisons), 'mur', 'bord', 'vide', 'deja'. */
  function simuler(plan, prog) {
    var x = plan.depart.x, y = plan.depart.y, d = plan.depart.d;
    var fait = plan.maisons.map(function () { return false; }), reste = plan.maisons.length;
    var pas = derouler(prog), trace = [], issue = 'reste';
    for (var k = 0; k < pas.length; k += 1) {
      var p = pas[k], e = { c: p.c, chemin: p.chemin, tour: p.tour, total: p.total, livre: -1, erreur: null };
      if (p.c === 'A') {
        var nx = x + DIRS[d][0], ny = y + DIRS[d][1];
        e.cx = nx; e.cy = ny;
        if (nx < 0 || ny < 0 || nx >= plan.cols || ny >= plan.rows) e.erreur = 'bord';
        else if (plan.obstacles[ny * plan.cols + nx]) e.erreur = 'mur';
        else { x = nx; y = ny; }
      } else if (p.c === 'G') d = (d + 3) % 4;
      else if (p.c === 'D') d = (d + 1) % 4;
      else if (p.c === 'C') {
        var idx = plan.maisonEn[y * plan.cols + x];
        if (idx === undefined) e.erreur = 'vide';
        else if (fait[idx]) e.erreur = 'deja';
        else { fait[idx] = true; reste -= 1; e.livre = idx; }
      }
      e.x = x; e.y = y; e.d = d;
      trace.push(e);
      if (e.erreur) { issue = e.erreur; break; }
      if (reste === 0) { issue = 'gagne'; break; }
    }
    return { trace: trace, issue: issue, fait: fait };
  }

  var api = { NIVEAUX: NIVEAUX, DIRS: DIRS, lire: lire, lireSolution: lireSolution, compter: compter,
    derouler: derouler, simuler: simuler };
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
  else racine.Tournee = api;
})(typeof window !== 'undefined' ? window : this);
