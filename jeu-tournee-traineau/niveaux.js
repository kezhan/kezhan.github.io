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
      { g: ['>.M'], cmd: 'AC', sol: 'AAC',
        mot: 'Avance jusqu\'à la maison, puis pose le cadeau.' },
      { g: ['>..M'], cmd: 'AC', sol: 'AAAC' },
      { g: ['>M.M'], cmd: 'AC', sol: 'ACAAC',
        mot: 'Deux maisons\u00a0: un cadeau pour chacune\u00a0!' },
      { g: ['..M', '>..'], cmd: 'AGC', sol: 'AAGAC',
        mot: 'La flèche violette fait tourner le traîneau.' },
      { g: ['>..', '..M'], cmd: 'ADC', sol: 'AADAC',
        mot: 'La flèche orange le fait tourner de l\'autre côté.' },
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
        mot: 'C\'est loin, et tu n\'as que 4 blocs. Essaie «\u00a0répéter\u00a0»\u00a0!' },
      { g: ['..#...', '>MMMM.', '@...#.'], cmd: 'AGDCR', max: 4, sol: '4(AC)',
        mot: 'Avancer, déposer, avancer, déposer… Qu\'est-ce qui se répète\u00a0?' },
      { g: ['>...', '##@.', '###M'], cmd: 'AGDCR', max: 6, sol: '3(A)D2(A)C',
        mot: 'Une boucle, puis on tourne.' },
      { g: ['.##M', '.@..', '...#', '>.#.'], cmd: 'AGDCR', max: 7, sol: '3(AGAD)C',
        mot: 'Un escalier\u00a0: la même marche, trois fois.' },
      { g: ['>.M', '.@.', 'M.M'], cmd: 'AGDCR', max: 6, sol: '3(AACD)',
        mot: 'Fais le tour du bonhomme de neige.' },
      { g: ['>...#M', '....#.', '......'], cmd: 'AGDCR', max: 9, sol: '3(A)D3(AAG)C',
        mot: 'Deux boucles à la suite, c\'est permis.' },
      { g: ['>.M.M', '##@#.', 'M.M..'], cmd: 'AGDCR', max: 13, par: 12, sol: '2(AAC)DAAD2(AAC)',
        mot: 'Un aller, un demi-tour, un retour.' },
      { g: ['>M..##', '..M..@', '#..M..', '##..MM', '###...'], cmd: 'AGDCR', max: 11, sol: '3(ACDAG)2(AC)',
        mot: 'La grande tournée\u00a0! Cherche ce qui se répète.' }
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

  /* Le plus court programme sans boucle qui livre les maisons restantes, depuis un état donné
   * ({ x, y, d, fait: [vrai/faux par maison] }, le départ par défaut). Rend une suite d'ordres (« AAGAC »), ou null.
   * Sert au coup de pouce des petits et à fabriquer les tournées surprises. */
  function chemin(plan, depuis, ordres) {
    var dep = depuis || { x: plan.depart.x, y: plan.depart.y, d: plan.depart.d, fait: [] };
    var plein = (1 << plan.maisons.length) - 1, m0 = 0;
    plan.maisons.forEach(function (m, i) { if (dep.fait[i]) m0 |= 1 << i; });
    ordres = ordres || 'AGDC';
    var cle = function (e) { return ((e.y * plan.cols + e.x) * 4 + e.d) * (plein + 1) + e.m; };
    var debut = { x: dep.x, y: dep.y, d: dep.d, m: m0, s: '' }, file = [debut], vus = {}, k = 0;
    vus[cle(debut)] = true;
    while (k < file.length) {
      var e = file[k]; k += 1;
      if (e.m === plein) return e.s;
      for (var i = 0; i < ordres.length; i += 1) {
        var c = ordres[i], n = null;
        if (c === 'G') n = { x: e.x, y: e.y, d: (e.d + 3) % 4, m: e.m };
        else if (c === 'D') n = { x: e.x, y: e.y, d: (e.d + 1) % 4, m: e.m };
        else if (c === 'A') {
          var nx = e.x + DIRS[e.d][0], ny = e.y + DIRS[e.d][1];
          if (nx >= 0 && ny >= 0 && nx < plan.cols && ny < plan.rows && !plan.obstacles[ny * plan.cols + nx]) n = { x: nx, y: ny, d: e.d, m: e.m };
        } else if (c === 'C') {
          var idx = plan.maisonEn[e.y * plan.cols + e.x];
          if (idx !== undefined && !(e.m & (1 << idx))) n = { x: e.x, y: e.y, d: e.d, m: e.m | (1 << idx) };
        }
        if (n && !vus[cle(n)]) { vus[cle(n)] = true; n.s = e.s + c; file.push(n); }
      }
    }
    return null;
  }

  /* Une tournée surprise, tirée au hasard et toujours soluble (la solution vient de « chemin »).
   * 4 ans : petite grille sans obstacle. 7 ans : sapins et bonshommes à contourner, « répéter » permis mais pas obligé. */
  function hasard(age, alea) {
    alea = alea || Math.random;
    var entre = function (a, b) { return a + Math.floor(alea() * (b - a + 1)); };
    for (var essai = 0; essai < 400; essai += 1) {
      var cols = age === 4 ? entre(3, 4) : entre(4, 5), rows = age === 4 ? entre(2, 3) : entre(3, 4);
      var cases = [], i, g = [];
      for (i = 0; i < cols * rows; i += 1) cases.push('.');
      var libre = function () { var k; do k = entre(0, cases.length - 1); while (cases[k] !== '.'); return k; };
      cases[libre()] = '^>v<'[entre(0, 3)];
      for (i = entre(2, 3); i > 0; i -= 1) cases[libre()] = 'M';
      if (age === 7) for (i = entre(3, 5); i > 0; i -= 1) cases[libre()] = alea() < 0.3 ? '@' : '#';
      for (i = 0; i < rows; i += 1) g.push(cases.slice(i * cols, (i + 1) * cols).join(''));
      var niv = { g: g, cmd: age === 4 ? 'AGDC' : 'AGDCR', sol: '' }, sol = chemin(lire(niv));
      if (!sol || sol.length < (age === 4 ? 6 : 8) || sol.length > (age === 4 ? 11 : 14)) continue;
      niv.sol = sol;
      if (age === 7) niv.mot = 'Tournée surprise\u00a0! Trouve ton chemin.';
      return niv;
    }
    return NIVEAUX[age][NIVEAUX[age].length - 1];
  }

  var api = { NIVEAUX: NIVEAUX, DIRS: DIRS, lire: lire, lireSolution: lireSolution, compter: compter,
    derouler: derouler, simuler: simuler, chemin: chemin, hasard: hasard };
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
  else racine.Tournee = api;
})(typeof window !== 'undefined' ? window : this);
