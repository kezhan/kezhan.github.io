// The measuring workshop, one step per school year (ticket K52): ★ nursery, then CP / Year 1 … CM2 / Years 5 and 6.
// The 24 benches of donnees.js keep their names, so every star already won stays; this file adds the new benches and says which step each one belongs to.
//   Mesures.ETAPES()      the six lists of benches ({ id, nom, dit, g }) ; g : 4 or 7, the drawer of the memory where its star is kept
//   Mesures.JUGES / SOLUTIONS[type]   the rules of the new kinds of challenge (their hands are in gestes.js)
// Never rename an id. Nothing is drawn here: verifier.js replays everything in node.
(function (racine) {
  'use strict';
  var M = racine.Mesures, I = M.interne, NB = I.NB, q = M.q, ent = I.ent, pris = I.pris, melange = I.melange, pb = I.pb, fig = I.fig, champs = I.champs, GEN = I.GEN, PETIT = I.PETIT, J = M.JUGES, R = M.SOLUTIONS;
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function nb(n, un, des) { return n + NB + (n > 1 ? des : un); }

  M.NEUFS = {
    4: [{ id: 'ruban', nom: 'Aussi long' }, { id: 'trois', nom: 'Lequel pèse le plus\u00a0?' }, { id: 'journee', nom: 'Avant, après' }],
    7: [
      { id: 'regle1', nom: 'Ma première règle' }, { id: 'tracer1', nom: 'Mes premiers traits' }, { id: 'barres', nom: 'Fabriquer un mètre' }, { id: 'tri1', nom: 'Centimètre ou mètre\u00a0?' },
      { id: 'kilos', nom: 'Combien de kilos\u00a0?' }, { id: 'pichet', nom: 'Combien de verres\u00a0?' }, { id: 'semaine', nom: 'Les jours et les mois' },
      { id: 'tri2', nom: 'Chaque chose à son unité' }, { id: 'thermo', nom: 'Le thermomètre' },
      { id: 'mm', nom: 'Au millimètre près' }, { id: 'tour', nom: 'Dérouler le tour' }, { id: 'bonds', nom: 'Combien de temps\u00a0?' }, { id: 'tri3', nom: 'Du millimètre à la tonne' },
      { id: 'carreler', nom: 'Poser le carrelage' }, { id: 'cadre', nom: 'Même tour, autre surface' },
      { id: 'ouvrir', nom: 'Ouvrir un angle' }, { id: 'triangle', nom: 'La moitié d’un rectangle' }, { id: 'imperial', nom: 'Pouces, livres et miles', en: true }
    ]
  };
  // the two courses differ in order only: litres and millilitres come in Year 2 in England, in CE2 in France
  var FR = [
    ['tailles', 'ruban', 'cubes', 'circuit', 'balance', 'trois', 'bocaux', 'durees', 'journee'],
    ['tri1', 'regle1', 'tracer1', 'barres', 'kilos', 'pichet', 'semaine'],
    ['regle', 'tracer', 'metre', 'masses', 'tri2', 'outils', 'thermo', 'convertir'],
    ['mm', 'verres', 'tour', 'bonds', 'tri3', 'problemes', 'plan'],
    ['carreler', 'cadre', 'contour', 'virgule', 'heures', 'doses'],
    ['surface', 'triangle', 'angles', 'ouvrir', 'volume', 'echelle', 'chantier']
  ], UK = [
    FR[0], FR[1],
    ['regle', 'tracer', 'metre', 'masses', 'verres', 'tri2', 'outils', 'thermo'],
    ['mm', 'tour', 'bonds', 'tri3', 'problemes', 'plan'],
    ['carreler', 'cadre', 'contour', 'convertir', 'virgule', 'heures', 'doses'],
    ['surface', 'triangle', 'angles', 'ouvrir', 'volume', 'echelle', 'imperial', 'chantier']
  ];
  var TOUS = {};
  [[4, M.ACT[4]], [4, M.NEUFS[4]], [7, M.ACT[7]], [7, M.GRANDS_ACT], [7, M.NEUFS[7]]].forEach(function (x) { x[1].forEach(function (a) { a.g = x[0]; if (!a.dit) a.dit = a.nom.replace(/\u00a0\?$/, ''); TOUS[a.id] = a; }); });
  M.TOUS = TOUS; M.ORDRES = { fr: FR, en: UK };
  M.ETAPES = function () { return (M.EN ? UK : FR).map(function (l) { return l.map(function (id) { return TOUS[id]; }); }); };
  M.NOMS_ETAPES = ['Première étape', 'Étape 1', 'Étape 2', 'Étape 3', 'Étape 4', 'Étape 5'];
  // the step to propose: the year of the player, then the next one that is not finished
  M.etape0 = function (porte, cran, finie) {
    var m = porte === 4 ? 0 : cran ? Math.max(1, Math.min(5, Math.floor(cran - 5))) : 1, k;
    if (porte === 4) return 0;
    for (k = m; k < 6; k++) if (!finie(k)) return k;
    return m;
  };

  /* ───────── ★ nursery ───────── */
  // ruban : make a ribbon as long as the object ; dec : the object does not start where the ribbon does
  function ruban(r, objet, a, b, dec, tol) {
    var S = M.SORTES[objet], t = ent(r, a, b);
    return { type: 'ruban', objet: objet, t: t, dec: dec ? ent(r, 12, Math.min(40, 98 - t)) : 0, tol: tol || 4,
      dit: 'Tire le ruban\u00a0: il doit être aussi long que ' + S.un + '.' + (dec ? ' Tu peux faire glisser ' + S.un + ' pour bien comparer.' : '') };
  }
  GEN[4].ruban = function (r) {
    var o = melange(r, ['crayon', 'planche', 'pinceau', 'vis']);
    return [ruban(r, o[0], 30, 50, false, 5), ruban(r, o[1], 60, 90, false, 5), ruban(r, o[2], 30, 55, true), ruban(r, o[3], 25, 45, true), ruban(r, o[0], 55, 80, true)];
  };
  PETIT.ruban = function (r) { return [ruban(r, 'crayon', 35, 55, false, 9), ruban(r, 'planche', 65, 90, false, 9), ruban(r, 'pinceau', 30, 60, false, 9)]; };
  J.ruban = function (d, e) {
    var x = e.l - d.t, un = M.SORTES[d.objet].un;
    return { ok: Math.abs(x) <= d.tol, aide: x > 0 ? 'Le ruban dépasse\u00a0: il est plus long que ' + un + '. Raccourcis-le.' : 'Le ruban s’arrête trop tôt\u00a0: il est plus court que ' + un + '. Tire encore.' };
  };
  R.ruban = function (d) { return { l: d.t }; };

  // trois : three things, a pair of scales for two: weigh, then say
  function trois(r, noms, mot) {
    var o = melange(r, noms), m = o.map(function (x) { return M.CHOSES[x].m; }), v = mot === 'lourd' ? Math.max.apply(null, m) : Math.min.apply(null, m);
    return { type: 'trois', objets: o, q: mot, rep: m.indexOf(v), dit: noms.length > 2 ? 'Pèse les objets deux par deux. Lequel est le plus ' + (mot === 'lourd' ? 'lourd' : 'léger') + ' de tous\u00a0?' : 'Pose les deux objets sur la balance. Lequel est le plus ' + (mot === 'lourd' ? 'lourd' : 'léger') + '\u00a0?' };
  }
  GEN[4].trois = function (r) {
    return [trois(r, ['plume', 'pomme', 'marteau'], 'lourd'), trois(r, ['ballon', 'cle', 'pot'], 'leger'), trois(r, ['ourson', 'cle', 'boule'], 'lourd'), trois(r, [pris(r, ['marteau', 'rabot']), 'pot', 'pomme'], 'leger'), trois(r, ['ballon', 'pomme', 'cle'], 'lourd')];
  };
  PETIT.trois = function (r) { return [trois(r, ['plume', 'marteau'], 'lourd'), trois(r, ['ballon', 'boule'], 'leger'), trois(r, ['pomme', 'pot'], 'lourd')]; };
  J.trois = function (d, e) {
    if (e.choix === d.rep) return { ok: true, aide: '' };
    return { ok: false, aide: 'Regarde la balance\u00a0: ' + M.CHOSES[d.objets[d.rep]].un + (d.q === 'lourd' ? ' fait descendre son plateau, c’est plus lourd.' : ' remonte, c’est plus léger.') };
  };
  R.trois = function (d) { return { choix: d.rep }; };

  // serie : put pictures or words in the order of time
  M.SUITES = {
    bougie: { n: 4, quoi: 'la bougie qui fond', pourquoi: 'La bougie brûle et fond\u00a0: elle est de plus en plus petite.' },
    pomme: { n: 3, quoi: 'la pomme que l’on mange', pourquoi: 'À chaque bouchée, il reste un peu moins de pomme.' },
    fleur: { n: 4, quoi: 'la fleur qui pousse', pourquoi: 'D’abord la graine, puis la tige grandit, et la fleur s’ouvre en dernier.' },
    maison: { n: 4, quoi: 'la maison que l’on construit', pourquoi: 'On monte les murs d’abord\u00a0: le toit se pose dessus, à la fin.' },
    jour: { n: 4, quoi: 'la journée', pourquoi: 'Le soleil se lève, il monte, il se couche, et puis c’est la nuit.' },
    poussin: { n: 3, quoi: 'l’œuf de la poule', pourquoi: 'D’abord l’œuf, puis il se fend, et le poussin sort.' }
  };
  function suite(r, nom, n) {
    var S = M.SUITES[nom], t = []; n = n || S.n;
    for (var i = 0; i < n; i++) t.push({ image: nom, i: i, sur: S.n });
    return serie(r, t, 'Range les images\u00a0: ' + S.quoi + '. Touche d’abord le début de l’histoire.', function () { return S.pourquoi; });
  }
  function serie(r, cartes, dit, pourquoi) {
    var o; do { o = melange(r, cartes.map(function (c, i) { return i; })); } while (o.every(function (x, i) { return x === i; }));
    return { type: 'serie', cartes: cartes, ordre: o, dit: dit, pourquoi: cartes.map(function (c, i) { return pourquoi(i); }) };
  }
  GEN[4].journee = function (r) { var l = melange(r, ['pomme', 'poussin']), g = melange(r, ['bougie', 'fleur', 'maison']); return [suite(r, l[0]), suite(r, l[1]), suite(r, g[0]), suite(r, 'jour'), suite(r, g[1])]; };
  PETIT.journee = function (r) { return [suite(r, 'pomme', 2), suite(r, 'poussin', 2), suite(r, 'bougie', 2)]; };
  // the first place where the order goes wrong, or -1
  M.faute = function (d, e) { for (var i = 0; i < d.cartes.length; i++) if (e.places[i] !== i) return i; return -1; };
  J.serie = function (d, e) { var i = M.faute(d, e); return { ok: i < 0, aide: i < 0 ? '' : d.pourquoi[i] }; };
  R.serie = function (d) { return { places: d.cartes.map(function (c, i) { return i; }) }; };

  /* ───────── step 1 : CP, Year 1 ───────── */
  GEN[7].regle1 = function (r) {
    var o = melange(r, Object.keys(M.PETITS)), n = melange(r, [3, 4, 5]).slice(0, 2).concat(melange(r, [6, 7, 8, 9]).slice(0, 2)), dit = ['Fais glisser la règle sous ', 'Mesure ', 'Mesure ', 'Mesure '];
    var t = n.map(function (cm, i) {
      return { type: 'regle', objet: o[i], mm: cm * 10, regle: { cm: 10, debut: 0, simple: true }, champs: champs(['cm'], [cm]),
        dit: dit[i] + M.PETITS[o[i]].un + (i ? ' avec la règle. Le zéro va juste au bout.' : '. Mets le zéro juste au bout, puis lis le nombre à l’autre bout.') };
    });
    t.push({ type: 'regle', objet: o[4], mm: 100, regle: { cm: 10, debut: 0, simple: true }, champs: champs(['cm'], [10]), dit: 'Et ' + M.PETITS[o[4]].un + '\u00a0? Tu vas lire un nombre à deux chiffres.' });
    return t;
  };
  GEN[7].tracer1 = function (r) {
    var n = melange(r, [2, 3, 4, 5]).slice(0, 2).concat(melange(r, [6, 7, 8, 9]).slice(0, 2)), k = ent(r, 2, 4), p = ent(r, 1, 3);
    function un(cm, dit) { return { type: 'tracer', mm: cm * 10, regle: { cm: 10, debut: 0, simple: true }, pas: 10, but: 'un trait de ' + q(cm, 'cm'), dit: dit }; }
    return n.map(function (cm, i) { return un(cm, 'Trace un trait de ' + q(cm, 'cm') + '.' + (i ? '' : ' Pose le zéro de la règle sur le point, puis tire le crayon.')); })
      .concat([un(k + p, 'Trace un trait qui mesure ' + q(p, 'cm') + ' de plus que ' + q(k, 'cm') + '.')]);
  };
  // barres : lay sticks end to end to fill the gap exactly
  function barres(r, cible, pieces, dit) { return { type: 'barres', cible: cible, pieces: melange(r, pieces), dit: dit }; }
  function texteBarres(c) { return c === 100 ? '1' + NB + 'm' : q(c, 'cm'); }
  GEN[7].barres = function (r) {
    var a = ent(r, 2, 4), b = ent(r, 6, 8);
    return [
      barres(r, 10, [a, 10 - a, a + 1, 9 - a < a ? 1 : 9 - a], 'Pose des baguettes bout à bout pour faire exactement 10' + NB + 'cm.'),
      barres(r, 20, [10, b, 10 - b, 9, 5], 'Cette fois, il faut 20' + NB + 'cm tout juste.'),
      barres(r, 100, [50, 20, 30, 40, 10], 'Un mètre, c’est cent centimètres. Fabrique 1' + NB + 'm avec les baguettes.'),
      barres(r, 100, [10, 20, 20, 30, 40, 50].slice(ent(r, 0, 1)), 'Fabrique encore 1' + NB + 'm, avec trois baguettes ou plus.'),
      barres(r, 100, pris(r, [[60, 30, 10, 20, 5], [70, 10, 20, 15, 40], [80, 5, 10, 5, 30]]), 'Dernier mètre\u00a0! Choisis bien tes baguettes.')
    ];
  };
  J.barres = function (d, e) {
    var s = I.somme(e.poses.map(function (i) { return d.pieces[i]; })), x = d.cible - s;
    return { ok: x === 0 && (!/trois baguettes/.test(d.dit) || e.poses.length > 2), aide: x < 0 ? 'Ça dépasse de ' + q(-x, 'cm') + '. Retire une baguette et prends-en une plus courte.' : x > 0 ? 'Il reste un trou de ' + q(x, 'cm') + '.' : 'Le compte est bon, mais il faut au moins trois baguettes.' };
  };
  R.barres = function (d) {
    var n = d.pieces.length, k, i, t, s;
    for (k = 1; k < (1 << n); k++) { t = []; s = 0; for (i = 0; i < n; i++) if (k & (1 << i)) { t.push(i); s += d.pieces[i]; } if (s === d.cible && J.barres(d, { poses: t }).ok) return { poses: t }; }
    return null;
  };
  // trier : each card goes into the crate of its unit
  M.REPERES = { mm: '1' + NB + 'mm, c’est un tout petit trait de la règle', cm: '1' + NB + 'cm, c’est à peu près la largeur d’un doigt', m: '1' + NB + 'm, c’est un grand pas', km: '1' + NB + 'km, c’est à peu près un quart d’heure de marche',
    g: '1' + NB + 'g, c’est à peu près un trombone', kg: '1' + NB + 'kg, c’est un litre d’eau', t: '1' + NB + 't, c’est à peu près une petite voiture' };
  var A_TRIER = [
    { p: 'clou', quoi: 'un clou', u: 'cm', vrai: 'Un clou mesure environ 5' + NB + 'cm', n: [1, 2] }, { p: 'crayon', quoi: 'un crayon', u: 'cm', vrai: 'Un crayon mesure environ 15' + NB + 'cm', n: [1, 2, 3] },
    { p: 'cuillere', quoi: 'une cuillère', u: 'cm', vrai: 'Une cuillère mesure environ 20' + NB + 'cm', n: [1, 2] }, { p: 'brosse', quoi: 'une brosse à dents', u: 'cm', vrai: 'Une brosse à dents mesure environ 15' + NB + 'cm', n: [1, 2, 3] },
    { p: 'livre', quoi: 'un livre', u: 'cm', vrai: 'Un livre mesure environ 20' + NB + 'cm', n: [1, 2, 3] },
    { p: 'porte', quoi: 'une porte', u: 'm', vrai: 'Une porte mesure environ 2' + NB + 'm de haut', n: [1, 2, 3] }, { p: 'maison', quoi: 'une maison', u: 'm', vrai: 'Une maison mesure environ 8' + NB + 'm de haut', n: [1, 2, 3] },
    { p: 'arbre', quoi: 'un grand arbre', u: 'm', vrai: 'Un grand arbre mesure environ 20' + NB + 'm', n: [1, 2, 3] }, { p: 'camion', quoi: 'un camion', u: 'm', vrai: 'Un camion mesure environ 8' + NB + 'm de long', n: [1, 2] }, { p: 'echelle', quoi: 'une échelle', u: 'm', vrai: 'Une échelle mesure environ 3' + NB + 'm', n: [1, 2] },
    { p: 'route', quoi: 'la route entre deux villes', u: 'km', vrai: 'Entre deux villes, il y a souvent 10, 50 ou 100' + NB + 'km', n: [2, 3] }, { p: 'train', quoi: 'un voyage en train', u: 'km', vrai: 'Un train roule pendant des dizaines de kilomètres', n: [2, 3] }, { p: 'avion', quoi: 'un voyage en avion', u: 'km', vrai: 'Un avion vole pendant des centaines de kilomètres', n: [2, 3] },
    { p: 'fourmi', quoi: 'une fourmi', u: 'mm', vrai: 'Une petite fourmi mesure environ 5' + NB + 'mm', n: [3] }, { p: 'graine', quoi: 'une graine de sésame', u: 'mm', vrai: 'Une graine de sésame mesure environ 3' + NB + 'mm', n: [3] }, { p: 'piece', quoi: 'l’épaisseur d’une pièce', u: 'mm', vrai: 'Une pièce est épaisse d’environ 2' + NB + 'mm', n: [3] },
    { p: 'pomme', quoi: 'une pomme', u: 'g', vrai: 'Une pomme pèse environ 150' + NB + 'g', n: [2, 3] }, { p: 'vis', quoi: 'une vis', u: 'g', vrai: 'Une vis pèse environ 5' + NB + 'g', n: [2, 3] }, { p: 'plume', quoi: 'une plume', u: 'g', vrai: 'Une plume pèse moins de 1' + NB + 'g', n: [2] },
    { p: 'sac', quoi: 'un gros sac de sable', u: 'kg', vrai: 'Un gros sac de sable pèse environ 25' + NB + 'kg', n: [2, 3] }, { p: 'chien', quoi: 'un gros chien', u: 'kg', vrai: 'Un gros chien pèse environ 30' + NB + 'kg', n: [2, 3] }, { p: 'velo', quoi: 'un vélo', u: 'kg', vrai: 'Un vélo pèse environ 15' + NB + 'kg', n: [2, 3] },
    { p: 'camion', quoi: 'un camion', u: 't', vrai: 'Un camion chargé pèse plus de 10' + NB + 't', n: [3] }, { p: 'elephant', quoi: 'un éléphant', u: 't', vrai: 'Un grand éléphant pèse environ 6' + NB + 't', n: [3] }, { p: 'avion', quoi: 'un avion de voyage', u: 't', vrai: 'Un avion de voyage pèse des dizaines de tonnes', n: [3] }
  ];
  M.A_TRIER = A_TRIER;
  function tri(r, niv, unites, combien) {
    var t = [], x = melange(r, A_TRIER.filter(function (a) { return a.n.indexOf(niv) >= 0 && unites.indexOf(a.u) >= 0; }));
    unites.forEach(function (u) { var i = x.findIndex(function (a) { return a.u === u; }); t.push(x.splice(i, 1)[0]); });
    while (t.length < combien) t.push(x.shift());
    return { type: 'trier', caisses: unites, cartes: melange(r, t), mesure: M.MESURE[unites[0]] || 'une masse', dit: unites[0] === 'g' || unites[0] === 'kg' ? 'Pour peser chaque chose, quelle unité\u00a0? Mets chaque carte dans sa caisse.' : 'Pour mesurer chaque chose, quelle unité\u00a0? Mets chaque carte dans sa caisse.' };
  }
  GEN[7].tri1 = function (r) { return [3, 4, 4, 4, 5].map(function (n) { return tri(r, 1, ['cm', 'm'], n); }); };
  GEN[7].tri2 = function (r) { return [tri(r, 2, ['cm', 'm'], 4), tri(r, 2, ['g', 'kg'], 4), tri(r, 2, ['cm', 'm', 'km'], 4), tri(r, 2, ['g', 'kg'], 5), tri(r, 2, ['cm', 'm', 'km'], 6)]; };
  GEN[7].tri3 = function (r) { return [tri(r, 3, ['mm', 'cm', 'm'], 5), tri(r, 3, ['kg', 't'], 4), tri(r, 3, ['mm', 'cm', 'm', 'km'], 6), tri(r, 3, ['g', 'kg', 't'], 6), tri(r, 3, ['mm', 'cm', 'm', 'km'], 7)]; };
  M.aideTri = function (d, c, u) { return c.vrai + '. ' + M.REPERES[c.u] + '\u00a0; ' + M.REPERES[u] + '.'; };
  J.trier = function (d, e) { var i = e.mis.findIndex(function (u, k) { return u !== d.cartes[k].u; }); return { ok: i < 0 && e.mis.length === d.cartes.length, aide: i < 0 ? '' : M.aideTri(d, d.cartes[i], e.mis[i]) }; };
  R.trier = function (d) { return { mis: d.cartes.map(function (c) { return c.u; }) }; };
  // kilos : the same scales as in donnees.js, with whole kilograms
  M.LOURDS = { sac: 'le sac de sable', chien: 'le chien', caisse: 'la caisse à outils', pot: 'le gros pot de peinture' };
  Object.keys(M.LOURDS).forEach(function (k) { if (!M.CHOSES['kg-' + k]) M.CHOSES['kg-' + k] = { un: M.LOURDS[k] }; });
  GEN[7].kilos = function (r) {
    var o = melange(r, Object.keys(M.LOURDS)), n = [ent(r, 2, 3), ent(r, 4, 5), ent(r, 6, 7), ent(r, 8, 9), ent(r, 11, 15)];
    return n.map(function (kg, i) { var x = 'kg-' + o[i % 4]; return { type: 'peser', objet: x, g: kg * 1000, masses: i > 3 ? [10000, 5000, 2000, 2000, 1000] : [5000, 2000, 2000, 1000], kilos: true, champs: champs(['kg'], [kg]), dit: 'Pose des masses sur l’autre plateau pour équilibrer la balance. Combien de kilos pèse ' + M.CHOSES[x].un + '\u00a0?' }; });
  };
  // pichet : how many glasses fill the jug?
  function pichet(n, depart, dit) { return { type: 'pichet', n: n, depart: depart || 0, max: 10, dit: dit }; }
  GEN[7].pichet = function (r) {
    var a = ent(r, 3, 4), b = ent(r, 5, 6), c = ent(r, 7, 9), d = pris(r, [3, 4]), e = pris(r, [2, 3]);
    return [pichet(a, 0, 'Verse des verres d’eau jusqu’à ce que le pichet soit plein. Combien de verres contient-il\u00a0?'), pichet(b, 0, 'Ce pichet est plus grand. Combien de verres faut-il pour le remplir\u00a0?'), pichet(c, 0, 'Et ce grand pichet, combien de verres contient-il\u00a0?'),
      pichet(2 * d, d, 'Le pichet est déjà à moitié plein, avec ' + d + ' verres. Combien de verres contient-il en tout\u00a0?'), pichet(3 * e, 2 * e, 'Il y a déjà ' + 2 * e + ' verres d’eau dans ce pichet. Remplis-le. Combien de verres contient-il en tout\u00a0?')];
  };
  J.pichet = function (d, e) {
    if (e.v + d.depart < d.n) return { ok: false, aide: 'Le pichet n’est pas encore plein. Verse encore.' };
    return { ok: e.choix === d.n, aide: d.depart ? 'Compte tout\u00a0: les ' + d.depart + ' verres du début, et ceux que tu as versés.' : 'Compte les verres vides sur la table\u00a0: un verre vide, c’est un verre versé.' };
  };
  R.pichet = function (d) { return { v: d.n - d.depart, choix: d.n }; };
  M.JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
  M.MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
  function mots(r, liste, i, n, dit) {
    var t = liste.slice(i, i + n);
    return serie(r, t.map(function (m) { return { mot: m }; }), dit, function (k) { return k ? 'Après ' + t[k - 1] + ', c’est ' + t[k] + '.' : 'On commence par ' + t[0] + '.'; });
  }
  GEN[7].semaine = function (r) {
    var a = ent(r, 0, 4), b = ent(r, 0, 3), c = ent(r, 0, 8), d = ent(r, 0, 7), t = ['le matin', 'le midi', 'l’après-midi', 'le soir', 'la nuit'];
    return [mots(r, M.JOURS, a, 3, 'Range ces trois jours dans l’ordre. Commence par ' + M.JOURS[a] + '.'),
      serie(r, t.map(function (m) { return { mot: m }; }), 'Range les moments de la journée, du lever du soleil jusqu’à la nuit.', function (k) { return k ? 'Après ' + t[k - 1] + ', c’est ' + t[k] + '.' : 'La journée commence le matin, quand le soleil se lève.'; }),
      mots(r, M.JOURS, 0, 7, 'Range toute la semaine, à partir de lundi.'), mots(r, M.MOIS, c, 4, 'Range ces quatre mois. Commence par ' + M.MOIS[c] + '.'), mots(r, M.MOIS, d, 5, 'Range ces cinq mois. Commence par ' + M.MOIS[d] + '.')];
  };

  /* ───────── step 2 : CE1, Year 2 ───────── */
  // thermo : read the thermometer, or bring the red line to the right place ; pas : what a small mark is worth
  function thermo(mode, v, pas, scene) {
    var d = { type: 'thermo', mode: mode, v: v, pas: pas, min: 0, max: 50, scene: scene };
    d.dit = mode === 'lire' ? 'Quelle température fait-il\u00a0? Lis le nombre tout en haut du trait rouge.' : 'Tire le trait rouge jusqu’à ' + q(v, 'degrés') + '.';
    if (mode === 'lire') d.champs = champs(['°'], [v]);
    return d;
  }
  function temps(v) { return v < 8 ? 'neige' : v < 20 ? 'nuage' : 'soleil'; }
  function pasDix(r, pas, a, b) { var v; do { v = pas * ent(r, Math.ceil(a / pas), Math.floor(b / pas)); } while (v % 10 === 0); return v; }
  GEN[7].thermo = function (r) {
    var a = 10 * ent(r, 1, 3), b = 10 * ent(r, 1, 4), c = pasDix(r, 5, 5, 45), d = pasDix(r, 2, 2, 38), e = pasDix(r, 2, 12, 38);
    if (b === a) b = a + 10;
    return [thermo('lire', a, 10, temps(a)), thermo('regler', b, 10, temps(b)), thermo('lire', c, 5, temps(c)), thermo('regler', d, 2, temps(d)), thermo('lire', e, 2, temps(e))];
  };
  J.thermo = function (d, e) {
    var ok = d.mode === 'lire' ? !!e.rep && e.rep[0] === d.v : e.t === d.v, bas = Math.floor(d.v / 10) * 10, petit = d.pas < 10 ? 'Entre ' + bas + ' et ' + (bas + 10) + ', chaque petit trait vaut ' + d.pas + ' degrés. Pars de ' + bas + ' et compte de ' + d.pas + ' en ' + d.pas + '.' : 'Cherche le nombre écrit juste à côté du haut du trait rouge.';
    return { ok: ok, aide: ok ? '' : d.mode === 'regler' ? (e.t > d.v ? 'C’est trop chaud\u00a0: il faut descendre.' : 'C’est trop froid\u00a0: il faut monter.') + (d.pas < 10 ? ' ' + petit : '') : petit };
  };
  R.thermo = function (d) { return d.mode === 'lire' ? { rep: [d.v] } : { t: d.v }; };

  /* ───────── step 3 : CE2, Year 3 ───────── */
  GEN[7].mm = function (r) {
    var o = melange(r, Object.keys(M.PETITS)), a = I.sansDizaine(r, 21, 48), b = I.sansDizaine(r, 31, 68), c = I.sansDizaine(r, 23, 44), t = I.sansDizaine(r, 25, 65), t2 = ent(r, 3, 6) * 10 + 1, deb = ent(r, 1, 2), R7 = { cm: 7, debut: 0 };
    function lit(i, mm, regle, u, dit) { return { type: 'regle', objet: o[i], mm: mm, regle: regle, champs: u === 'mm' ? champs(['mm'], [mm]) : champs(['cm', 'mm'], [Math.floor(mm / 10), mm % 10]), dit: dit }; }
    function trait(mm, dit) { return { type: 'tracer', mm: mm, regle: R7, but: 'un trait de ' + M.cmmm(mm), dit: dit }; }
    if (t2 === t) t2 = t > 50 ? 41 : 61;
    return [lit(0, a, R7, '2', 'Mesure ' + M.PETITS[o[0]].un + '\u00a0: les centimètres, puis les petits traits en plus.'), trait(t, 'Trace un trait de ' + M.cmmm(t) + '. Pose le zéro de la règle sur le point, puis tire le crayon.'),
      lit(1, b, R7, 'mm', 'Mesure ' + M.PETITS[o[1]].un + ' tout en millimètres. 1' + NB + 'cm vaut 10' + NB + 'mm.'), trait(t2, 'Trace un trait de ' + q(t2, 'mm') + '. C’est un petit trait après ' + q((t2 - 1) / 10, 'cm') + '.'),
      lit(2, c, { cm: 7, debut: deb }, 'mm', 'La règle est cassée\u00a0: elle commence à ' + deb + '. Combien de millimètres mesure ' + M.PETITS[o[2]].un + '\u00a0?')];
  };
  // tour : tap each side to unroll it on the line, then add
  function contour(pts, dit) {
    var c = pts.map(function (p, i) { var n = pts[(i + 1) % pts.length]; return Math.round(Math.hypot(n[0] - p[0], n[1] - p[1])); });
    return { type: 'tour', pts: pts, cotes: c, champs: champs(['cm'], [I.somme(c)]), dit: dit };
  }
  GEN[7].tour = function (r) {
    var a = I.deuxCotes(r, 5, 9, 2, 5), c = ent(r, 3, 6), t = pris(r, [[3, 4], [4, 3], [6, 8], [8, 6]]), L = ent(r, 6, 9), H = ent(r, 4, 6), x = ent(r, 2, L - 3), y = ent(r, 2, H - 2), m = ent(r, 3, 5), suiteDit = 'Touche chaque côté pour le dérouler, puis calcule le tour en entier.';
    return [contour([[0, 0], [a[0], 0], [a[0], a[1]], [0, a[1]]], 'Le périmètre, c’est la longueur du tour. Touche chaque côté pour le dérouler, puis additionne.'), contour([[0, t[1]], [t[0], t[1]], [0, 0]], suiteDit), contour([[0, 0], [c, 0], [c, c], [0, c]], 'Un carré\u00a0: ses quatre côtés sont pareils. Déroule-les, puis calcule le périmètre.'),
      contour([[0, 4], [3, 0], [6, 4], [6, 4 + m], [0, 4 + m]], suiteDit), contour([[0, 0], [x, 0], [x, y], [L, y], [L, H], [0, H]], suiteDit)];
  };
  J.tour = function (d, e) {
    var ok = !!e.rep && e.rep[0] === d.champs[0].v, n = d.cotes.length - e.faits.length;
    return { ok: ok, aide: ok ? '' : n ? 'Il manque ' + nb(n, 'côté', 'côtés') + '\u00a0: déroule tout le tour avant de compter.' : 'Additionne les morceaux du ruban\u00a0: ' + e.faits.map(function (i) { return d.cotes[i]; }).join(' + ') + '.' };
  };
  R.tour = function (d) { return { faits: d.cotes.map(function (c, i) { return i; }), rep: [d.champs[0].v] }; };
  // bonds : jump along the time line from the start to the end, then write how long it took
  function bonds(a, b, sauts, quoi) {
    var t = b - a, h = Math.floor(t / 60);
    return { type: 'bonds', debut: a, fin: b, sauts: sauts, champs: t < 60 ? champs(['min'], [t]) : champs(['h', 'min'], [h, t % 60]), dit: quoi + ' commence à ' + I.montre(a) + ' et finit à ' + I.montre(b) + '. Avance par bonds sur la ligne du temps.' };
  }
  GEN[7].bonds = function (r) {
    var a = 60 * ent(r, 8, 11), b = 60 * ent(r, 13, 16) + 10 * ent(r, 1, 2), c = 60 * ent(r, 8, 16) + 10 * ent(r, 3, 5), d = 60 * ent(r, 9, 15) + 30, e = 60 * ent(r, 8, 10) + 5 * pris(r, [7, 8, 9]);
    return [bonds(a, a + 10 * ent(r, 2, 5), [10, 5], 'Le dessin animé'), bonds(b, b + 5 * pris(r, [5, 7]), [10, 5], 'La récréation'), bonds(c, c + 60 + 10 * ent(r, 0, 2), [60, 10, 5], 'Le match'), bonds(d, d + 60 + 10 * pris(r, [4, 5]), [60, 10, 5], 'Le film'), bonds(e, e + 60 * ent(r, 1, 2) + 5 * pris(r, [5, 7, 9]), [60, 10, 5], 'La promenade')];
  };
  J.bonds = function (d, e) {
    var ok = !!e.rep && I.somme(e.rep.map(function (v, i) { return v * (d.champs[i].u === 'h' ? 60 : 1); })) === d.fin - d.debut && e.t === d.fin && (e.rep.length < 2 || e.rep[1] < 60);
    return { ok: ok, aide: ok ? '' : e.t !== d.fin ? 'Avance d’abord jusqu’à ' + I.montre(d.fin) + '.' : 'Ajoute la durée de tous les bonds\u00a0: ' + e.faits.map(function (x) { return q(x === 60 ? 1 : x, x === 60 ? 'h' : 'min'); }).join(' + ') + '.' };
  };
  R.bonds = function (d) { var t = d.debut, f = []; while (t < d.fin) { var s = d.sauts.find(function (x) { return t + x <= d.fin; }); if (!s) return null; f.push(s); t += s; } return { t: t, faits: f, rep: d.champs.map(function (c) { return c.v; }) }; };

  /* ───────── step 4 : CM1, Year 4 ───────── */
  // carreler : lay a tile on every square, then give the area ; a half tile (x, y, corner) counts for a half
  function carreler(pleins, moities, dit) { return { type: 'carreler', cases: pleins, moities: moities, L: Math.max.apply(null, pleins.concat(moities).map(function (c) { return c[0]; })) + 1, H: Math.max.apply(null, pleins.concat(moities).map(function (c) { return c[1]; })) + 1, champs: champs(['cm²'], [pleins.length + moities.length / 2]), dit: dit }; }
  function pave(a, b, sauf) { var t = [], x, y; for (y = 0; y < b; y++) for (x = 0; x < a; x++) if (!sauf || !sauf(x, y)) t.push([x, y]); return t; }
  GEN[7].carreler = function (r) {
    var a = ent(r, 4, 6), b = ent(r, 2, 3), L = ent(r, 5, 7), H = ent(r, 3, 4), x = ent(r, 1, 3), y = ent(r, 1, H - 1), c = ent(r, 1, 2), l = ent(r, 5, 7), k = ent(r, 1, 2) * 2, m = [], i, s = 'Pose un carreau sur chaque case, puis dis combien de carreaux mesure la surface.';
    for (i = 0; i < k / 2; i++) { m.push([2 * i, 0, 'bd'], [2 * i + 1, 0, 'bg']); }
    return [carreler(pave(a, b), [], 'L’aire, c’est la place que prend une surface. Pose un carreau sur chaque case, puis compte-les. Un carreau mesure 1' + NB + 'cm².'), carreler(pave(L, H, function (u, v) { return u >= L - x && v < y; }), [], s), carreler(pave(l, 4, function (u, v) { return v > 0 && v < 3 && u >= c && u < l - c; }), [], s),
      carreler(pave(k, 2).map(function (p) { return [p[0], p[1] + 1]; }), m, 'Attention aux demi-carreaux\u00a0: deux moitiés font un carreau entier. Quelle est l’aire\u00a0?'), carreler(pave(4, 3, function (u, v) { return (u === 0 || u === 3) && v !== 1; }), [[0, 0, 'bd'], [3, 0, 'bg'], [0, 2, 'hd'], [3, 2, 'hg']], 'Pose les carreaux et les demi-carreaux. Quelle est l’aire de cette table\u00a0?')];
  };
  J.carreler = function (d, e) {
    var tout = d.cases.length + d.moities.length, n = tout - e.faits.length, ok = !!e.rep && e.rep[0] === d.champs[0].v && !n;
    return { ok: ok, aide: ok ? '' : n ? 'Il reste ' + nb(n, 'case vide', 'cases vides') + '\u00a0: pose tous les carreaux d’abord.' : d.moities.length ? 'Il y a ' + nb(d.cases.length, 'carreau entier', 'carreaux entiers') + ' et ' + d.moities.length + ' moitiés. Deux moitiés font 1 carreau.' : 'Compte rangée par rangée, et ajoute les rangées.' };
  };
  R.carreler = function (d) { return { faits: d.cases.concat(d.moities).map(function (c, i) { return i; }), rep: [d.champs[0].v] }; };
  // cadre : pull the corner of a rectangle until it has the perimeter, the area, or both
  function cadre(per, aire, dit, modele) { return { type: 'cadre', per: per, aire: aire, modele: modele || null, L: 10, H: 7, dit: dit }; }
  GEN[7].cadre = function (r) {
    var p = 2 * ent(r, 6, 11), a = pris(r, [12, 15, 18, 20, 21, 24]), m = pris(r, [[4, 3, 6, 2], [6, 2, 4, 3], [6, 3, 9, 2], [6, 4, 8, 3], [5, 4, 10, 2], [8, 3, 6, 4]]), x = pris(r, [[5, 2, 4, 3], [6, 3, 5, 4], [7, 3, 6, 4], [8, 2, 6, 4]]), s = [ent(r, 5, 9), ent(r, 2, 4)];
    return [cadre(p, 0, 'Tire le coin du rectangle\u00a0: son périmètre, le tour, doit mesurer ' + q(p, 'cm') + '.'), cadre(0, a, 'Tire le coin du rectangle\u00a0: son aire doit mesurer ' + q(a, 'cm²') + '.'),
      cadre(0, m[0] * m[1], 'Fais un rectangle qui a la même aire que le bleu, mais une autre forme.', [m[0], m[1]]), cadre(2 * (x[0] + x[1]), 0, 'Fais un rectangle qui a le même périmètre que le bleu, mais une autre forme.', [x[0], x[1]]),
      cadre(2 * (s[0] + s[1]), s[0] * s[1], 'Trouve le rectangle qui a un périmètre de ' + q(2 * (s[0] + s[1]), 'cm') + ' et une aire de ' + q(s[0] * s[1], 'cm²') + '.')];
  };
  J.cadre = function (d, e) {
    var p = 2 * (e.a + e.b), s = e.a * e.b, m = d.modele, meme = m && (e.a === m[0] && e.b === m[1] || e.a === m[1] && e.b === m[0]);
    if (meme) return { ok: false, aide: 'C’est le même rectangle que le bleu. Cherche une autre forme.' };
    if (d.per && p !== d.per) return { ok: false, aide: 'Le tour mesure ' + e.a + ' + ' + e.b + ' + ' + e.a + ' + ' + e.b + ' = ' + q(p, 'cm') + '. Il faut ' + q(d.per, 'cm') + '.' };
    if (d.aire && s !== d.aire) return { ok: false, aide: 'L’aire mesure ' + e.a + ' × ' + e.b + ' = ' + q(s, 'cm²') + '. Il faut ' + q(d.aire, 'cm²') + '.' };
    return { ok: true, aide: '' };
  };
  R.cadre = function (d) { for (var a = d.L; a > 0; a--) for (var b = 1; b <= d.H; b++) if (J.cadre(d, { a: a, b: b }).ok) return { a: a, b: b }; return null; };

  /* ───────── step 5 : CM2, Years 5 and 6 ───────── */
  // ouvrir : turn the red arm of the protractor until the angle is right
  function ouvrir(a, dit, calcul) { return { type: 'ouvrir', a: a, dit: dit, calcul: calcul || '' }; }
  GEN[7].ouvrir = function (r) {
    var a = 10 * ent(r, 2, 8), b = 10 * ent(r, 10, 16), c = 10 * ent(r, 3, 15) + 5, k = pris(r, [2, 3]), e = 10 * ent(r, 3, 15);
    return [ouvrir(a, 'Tourne le bras rouge pour faire un angle de ' + q(a, 'degrés') + '.'), ouvrir(b, 'Un angle plus ouvert qu’un angle droit\u00a0: fais ' + q(b, 'degrés') + '.'), ouvrir(c, 'Fais un angle de ' + q(c, 'degrés') + '. Un petit trait vaut 5 degrés.'),
      ouvrir(90 / k, 'Un angle droit mesure 90 degrés. Fais un angle ' + k + ' fois plus petit.', '90 ÷ ' + k + ' = ' + 90 / k), ouvrir(180 - e, 'Un angle plat mesure 180 degrés. Fais l’angle qu’il faut ajouter à ' + q(e, 'degrés') + ' pour faire un angle plat.', '180 − ' + e + ' = ' + (180 - e))];
  };
  J.ouvrir = function (d, e) {
    var ok = e.a === d.a;
    return { ok: ok, aide: ok ? '' : (e.a > d.a ? 'Ton angle est trop ouvert' : 'Ton angle est trop fermé') + '\u00a0: le bras est sur ' + e.a + '. ' + (d.calcul ? 'Cherche d’abord le bon nombre\u00a0: ' + d.calcul.replace(/ = .*/, '') + '.' : 'Pars du zéro, à droite, et monte jusqu’à ' + d.a + '.') };
  };
  R.ouvrir = function (d) { return { a: d.a }; };
  GEN[7].triangle = function (r) {
    function pair(a, b) { var x, y; do { x = ent(r, a, b); y = ent(r, 3, 8); } while (x * y % 2 || x === y); return [x, y]; }
    var a = pair(5, 10), b = pair(6, 12), c = pair(4, 9), d = [2 * ent(r, 3, 6), ent(r, 3, 7)], e = pair(5, 9), h = ent(r, 2, 4) * 2;
    function aire(t, x, cas) { return pb(t, 'cm²', x[0] * x[1] / 2, 'le rectangle mesure ' + x[0] + ' × ' + x[1] + ' = ' + x[0] * x[1] + ', et la moitié fait ' + x[0] * x[1] / 2, 'Calcule l’aire du rectangle en pointillé, puis prends la moitié.', fig('demi', { a: x[0], b: x[1], cas: cas, u: 'cm' })); }
    while (String(e) === String(a)) e = pair(5, 9);
    return [aire('Ce triangle est la moitié du rectangle en pointillé. Quelle est l’aire du triangle\u00a0?', a, 'coin'), aire('Le sommet est au milieu. Regarde les deux petits morceaux qui restent\u00a0: quelle est l’aire du triangle\u00a0?', b, 'milieu'), aire('Quelle est l’aire de ce triangle\u00a0?', e, 'coin'),
      pb('L’aire du triangle est de ' + q(d[0] * d[1] / 2, 'cm²') + '. Combien mesure le côté marqué «\u00a0?\u00a0»\u00a0?', 'cm', d[1], 'le rectangle mesure 2 × ' + d[0] * d[1] / 2 + ' = ' + d[0] * d[1] + ', et ' + d[0] + ' × ' + d[1] + ' = ' + d[0] * d[1], 'Le rectangle est deux fois plus grand que le triangle.', fig('demi', { a: d[0], b: d[1], cas: 'coin', u: 'cm', cache: 'b' })),
      pb('Un pignon\u00a0: un rectangle, et un triangle de ' + q(h, 'cm') + ' de haut posé dessus. Quelle est l’aire en tout\u00a0?', 'cm²', c[0] * c[1] + c[0] * h / 2, 'le rectangle fait ' + c[0] + ' × ' + c[1] + ' = ' + c[0] * c[1] + ', le triangle la moitié de ' + c[0] + ' × ' + h + ', c’est-à-dire ' + c[0] * h / 2 + ', et ' + c[0] * c[1] + ' + ' + c[0] * h / 2 + ' = ' + (c[0] * c[1] + c[0] * h / 2), 'Calcule les deux aires, puis ajoute-les.', fig('pignon', { a: c[0], b: c[1], h: h, u: 'cm' }))];
  };
  // English page only: the old units still met every day in Britain (rounded, and said to be so)
  GEN[7].imperial = function (r) {
    var a = 2 * ent(r, 2, 6), b = ent(r, 2, 6), c = ent(r, 2, 4), d = ent(r, 2, 9), e = ent(r, 2, 8);
    return [pb('Un pouce mesure environ 2,5' + NB + 'cm. Une planchette mesure ' + a + ' pouces de large. Combien de centimètres, environ\u00a0?', 'cm', a * 2.5, a + ' × 2,5 = ' + a * 2.5, 'Deux pouces font 5' + NB + 'cm. Compte les pouces deux par deux.', 'regle'),
      pb('5 miles, c’est environ 8' + NB + 'km. Combien de kilomètres font ' + 5 * d + ' miles, environ\u00a0?', 'km', 8 * d, '5 × ' + d + ' = ' + 5 * d + ', et 8 × ' + d + ' = ' + 8 * d, 'Cherche combien de fois 5 il y a dans ' + 5 * d + '.', 'route'),
      pb('Une livre pèse environ 450' + NB + 'g. Combien de grammes pèsent ' + b + ' livres de clous, environ\u00a0?', 'g', 450 * b, b + ' × 450 = ' + M.nombre(450 * b), 'Calcule d’abord ' + b + ' × 400, puis ' + b + ' × 50.', 'balance'),
      pb('Une pinte contient environ 570' + NB + 'ml. Combien de millilitres contiennent ' + c + ' pintes de lait, environ\u00a0?', 'ml', 570 * c, c + ' × 570 = ' + M.nombre(570 * c), 'Calcule d’abord ' + c + ' × 500, puis ' + c + ' × 70.', 'verre'),
      pb('Un panneau indique ' + q(8 * e, 'km') + '. 8' + NB + 'km, c’est environ 5 miles. Combien de miles, environ\u00a0?', 'miles', 5 * e, '8 × ' + e + ' = ' + 8 * e + ', et 5 × ' + e + ' = ' + 5 * e, 'Cherche combien de fois 8 il y a dans ' + 8 * e + '.', 'route')];
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(typeof window !== 'undefined' ? window : globalThis);
