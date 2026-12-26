// La boîte à mélodies : la musique et les règles. Tout ce qui est « juste ou faux » est ici (les notes, les gammes, les airs,
// les défis tirés au sort), pour que verifier.js puisse tout relire sans ouvrir le jeu (node verifier.js).
//   Melodies.air('do ré mi:2')          une suite de notes : [{ m: hauteur midi ou null, d: durée en temps }]
//   Melodies.ACTIVITES[age]             la liste des activités (6 à 4 ans, 8 à 7 ans, plus l'atelier libre à 4 ans)
//   Melodies.manches(age, id, hasard)   les manches d'une activité, tirées avec la fonction hasard (0 ≤ x < 1)
(function (racine) {
'use strict';
var M = {}, NB = '\u00a0';

/* ───────────── les notes : « do » est le do d'une boîte à musique (midi 72) ; « do- » une octave plus bas, « do+ » plus haut ───────────── */
var DEGRE = { 'do': 0, 'ré': 2, 'mib': 3, 'mi': 4, 'fa': 5, 'fa#': 6, 'sol': 7, 'lab': 8, 'la': 9, 'sib': 10, 'si': 11 };
var NOMS = { 0: 'do', 2: 'ré', 3: 'mi bémol', 4: 'mi', 5: 'fa', 6: 'fa dièse', 7: 'sol', 8: 'la bémol', 9: 'la', 10: 'si bémol', 11: 'si' };
M.COULEURS = { 0: '#f0705f', 1: '#c9583f', 2: '#f79c45', 3: '#b98a2e', 4: '#f8cf4a', 5: '#8fcb62', 6: '#6d9e4a', 7: '#45c1ae', 8: '#5478b8', 9: '#6aa9f0', 10: '#8767c4', 11: '#b48af0' };
M.midi = function (nom) {
  var x = /^([a-zé]+#?)([-+]*)$/.exec(nom);
  if (!x || DEGRE[x[1]] === undefined) throw new Error('note inconnue : ' + nom);
  var o = 0; x[2].split('').forEach(function (c) { o += c === '+' ? 12 : -12; });
  return 72 + DEGRE[x[1]] + o;
};
M.nom = function (m) { return NOMS[((m % 12) + 12) % 12]; };
M.couleur = function (m) { return M.COULEURS[((m % 12) + 12) % 12]; };
M.air = function (texte) {
  return texte.trim().split(/\s+/).map(function (x) { var p = x.split(':'); return { m: p[0] === '_' ? null : M.midi(p[0]), d: p[1] ? +p[1] : 1 }; });
};
M.duree = function (air) { return air.reduce(function (s, n) { return s + n.d; }, 0); };
M.colle = function () { var r = []; [].slice.call(arguments).forEach(function (a) { a.forEach(function (n) { r.push({ m: n.m, d: n.d }); }); }); return r; };
M.transpose = function (air, k) { return air.map(function (n) { return { m: n.m === null ? null : n.m + k, d: n.d }; }); };
// du majeur au mineur (tonique do) : le mi et le la descendent d'un demi-ton
M.mineur = function (air) { return air.map(function (n) { var p = n.m === null ? -1 : n.m % 12; return { m: p === 4 || p === 9 ? n.m - 1 : n.m, d: n.d }; }); };
function notes(t) { return t.split(' ').map(M.midi); }
M.GAMMES = {
  penta: { nom: '5 notes', dit: 'Cinq notes qui vont toujours bien ensemble.', notes: notes('do ré mi sol la do+') },
  majeur: { nom: '7 notes', dit: 'Les sept notes de do majeur.', notes: notes('do ré mi fa sol la si do+') }
};
var PENTA = notes('do ré mi sol la do+'), MAJEUR = notes('do ré mi fa sol la si do+');

/* ───────────── les airs ───────────── */
M.AIRS = {                                    // les airs connus : tous traditionnels, ou du domaine public depuis longtemps
  jacques: { nom: 'Frère Jacques', origine: 'comptine traditionnelle', notes: M.air('do ré mi do do ré mi do mi fa sol:2 mi fa sol:2') },
  lune: { nom: 'Au clair de la lune', origine: 'chanson traditionnelle', A: M.air('do do do ré mi:2 ré:2 do mi ré ré do:4'), B: M.air('ré ré ré ré la-:2 la-:2 ré do si- la- sol-:4') },
  maman: { nom: 'Ah' + NB + '! vous dirai-je, maman', origine: 'chanson traditionnelle', A: M.air('do do sol sol la la sol:2 fa fa mi mi ré ré do:2'), B: M.air('sol sol fa fa mi mi ré:2') },
  tabac: { nom: 'J’ai du bon tabac', origine: 'chanson traditionnelle', notes: M.air('do ré mi do ré:2 ré mi fa:2 fa:2 mi:2 mi:2 do ré mi do ré:2 ré mi fa:2 sol:2 do:4') },
  pont: { nom: 'Sur le pont d’Avignon', origine: 'chanson traditionnelle', notes: M.air('do do do:2 ré ré ré:2 mi fa sol do si- do ré sol- do do do:2 ré ré ré:2 mi fa sol do ré si- do:2') },
  joie: { nom: 'L’hymne à la joie', origine: 'Beethoven, 1824', notes: M.air('mi mi fa sol sol fa mi ré do do ré mi mi:1.5 ré:0.5 ré:2') }
};
// l'air de la boîte, composé pour ce jeu : une valse. Il se complète à mesure que les pièces reviennent.
M.RITOURNELLE = {
  nom: 'La ritournelle de Picot', bpm: 138,
  notes: M.air('sol mi sol do+:2 sol la fa la sol:3 sol mi sol do+:2 la sol ré mi do:3 ré mi fa mi:2 do fa sol la sol:3 sol mi sol do+:2 la sol fa ré do:3'),
  basse: M.air('do-- do-- fa-- do-- do-- fa-- sol-- do-- sol-- do-- fa-- sol-- do-- fa-- sol-- do--').map(function (n) { return { m: n.m, d: 3 }; })
};
// quelles notes sonnent quand n pièces sur t sont en place (toujours quelques-unes ; toutes à la fin)
M.presente = function (i, n, t) { var k = M.RITOURNELLE.notes.length; return (i * 7) % k < Math.max(5, Math.round(k * n / t)); };

// de petites phrases gaies composées pour les défis des petits (pentatoniques)
var PHRASES = ['sol mi sol mi la sol mi:2', 'do mi sol la sol mi do:2', 'mi sol la sol mi ré do:2', 'sol la do+ la sol mi sol:2', 'do ré mi sol mi ré do:2'].map(M.air);

/* ───────────── les activités ───────────── */
// piece : la pièce de la boîte que l'on regagne ; oreille : on peut y jouer « à l'oreille seule »
M.ACTIVITES = {
  4: [
    { id: 'aigu', nom: 'La souris et l’ours', piece: 'manivelle', oreille: true },
    { id: 'fort', nom: 'Le chat qui dort', piece: 'ressort', oreille: true },
    { id: 'vite', nom: 'La tortue et le lièvre', piece: 'cylindre', oreille: true },
    { id: 'monte', nom: 'Le ballon et le toboggan', piece: 'peigne', oreille: true },
    { id: 'pareil', nom: 'Les tiroirs jumeaux', piece: 'miroir', oreille: true },
    { id: 'bulles', nom: 'Ma première mélodie', piece: 'danseuse' },
    { id: 'atelier', nom: 'Mon atelier', libre: true }
  ],
  7: [
    { id: 'echo', nom: 'L’écho du peigne', quoi: 'Rejouer une mélodie à l’oreille', piece: 'manivelle', oreille: true },
    { id: 'intrus', nom: 'La note qui a bougé', quoi: 'Trouver ce qui a changé', piece: 'ressort', oreille: true },
    { id: 'maison', nom: 'Retour à la maison', quoi: 'Finir une phrase musicale', piece: 'roue', oreille: true },
    { id: 'reponse', nom: 'Question, réponse', quoi: 'Répondre à une mélodie', piece: 'cylindre', oreille: true },
    { id: 'humeur', nom: 'Soleil et lune', quoi: 'Changer la couleur d’un air', piece: 'miroir' },
    { id: 'forme', nom: 'Couplet et refrain', quoi: 'Reconnaître les parties A et B', piece: 'peigne', oreille: true },
    { id: 'basse', nom: 'La basse de l’ours', quoi: 'Accompagner une mélodie', piece: 'clochettes' },
    { id: 'atelier', nom: 'Mon atelier', quoi: 'Composer, écouter, garder', piece: 'danseuse' }
  ]
};
M.PIECES = {
  manivelle: 'la manivelle', ressort: 'le ressort', cylindre: 'le cylindre à picots', peigne: 'le peigne', miroir: 'le miroir',
  danseuse: 'la souris danseuse', roue: 'la roue dentée', clochettes: 'les clochettes'
};
M.compte = function (age) { return M.ACTIVITES[age].filter(function (a) { return !a.libre; }); };

/* ───────────── le hasard ───────────── */
M.hasard = function (graine) {
  var a = (graine >>> 0) + 0x9e3779b9;
  return function () { a |= 0; a = a + 0x6D2B79F5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
};
function un(r, t) { return t[Math.floor(r() * t.length)]; }
function melange(r, t) { var s = t.slice(), i, j, x; for (i = s.length - 1; i > 0; i--) { j = Math.floor(r() * (i + 1)); x = s[i]; s[i] = s[j]; s[j] = x; } return s; }
M.melange = melange;
// n réponses « a » ou « b » où les deux se présentent, sans jamais trois fois la même de suite
function alterne(r, n, a, b) { var s, k; do { s = []; for (k = 0; k < n; k++) s.push(r() < 0.5 ? a : b); } while (s.indexOf(a) < 0 || s.indexOf(b) < 0 || s.some(function (x, i) { return i > 1 && x === s[i - 1] && x === s[i - 2]; })); return s; }
// une petite mélodie sur les notes g : elle part de l'une des trois premières, avance par petits pas, jamais deux fois la même de suite
function marche(r, g, n, fin) {
  var s, k, p, q;
  do {
    p = Math.floor(r() * Math.min(3, g.length)); s = [p];
    for (k = 1; k < n; k++) { do { q = p + un(r, [-2, -1, -1, 1, 1, 2]); } while (q < 0 || q >= g.length); p = q; s.push(p); }
  } while ((fin !== undefined && s[n - 1] !== fin) || (n > 3 && s.some(function (x, i) { return i > 2 && x === s[i - 2] && s[i - 1] === s[i - 3]; })));
  return s.map(function (i, k) { return { m: g[i], d: k === n - 1 ? 2 : 1 }; });
}
M.marche = marche;

/* ───────────── les manches ─────────────
   t : le moteur (voir jeu.js) ; dit : la consigne (dite à voix haute) ; apres : ce qu'on dit quand c'est gagné ; aide : après une erreur */
var G = M.G = {};

/* ── 4 ans ── */
G.aigu = function (r) {
  var ou = alterne(r, 3, 'haut', 'bas'), tb = melange(r, ['guitare', 'accordeon', 'xylo']);
  var HAUT = [84, 86, 88], BAS = [48, 50, 52];
  function etage(k, motif) {
    var b = un(r, ou[k] === 'haut' ? HAUT : BAS), a = motif ? [0, un(r, [2, 4]), 0] : [0, 0];
    return { t: 'etages', timbre: tb[k], bpm: motif ? 110 : 80, air: a.map(function (x, i) { return { m: b + x, d: i === a.length - 1 ? 2 : 1 }; }), bon: ou[k],
      dit: ['Écoute le son. Il est aigu, comme la souris' + NB + '? Ou grave, comme l’ours' + NB + '?', 'Et celui-ci' + NB + '? Chez la souris, ou chez l’ours' + NB + '?', 'Écoute la petite mélodie. Elle est aiguë, ou grave' + NB + '?'][k],
      aide: ou[k] === 'haut' ? 'C’est un son aigu, tout fin. Il va en haut, chez la souris.' : 'C’est un son grave, bien gros. Il va en bas, chez l’ours.',
      apres: ou[k] === 'haut' ? 'Oui' + NB + '! C’est aigu, comme la souris.' : 'Oui' + NB + '! C’est grave, comme l’ours.' };
  }
  function deux(ecart, quoi, timbre) {
    var bas = un(r, [55, 57, 60]), h = bas + ecart, bon = Math.floor(r() * 2), hautEn = quoi === 'aigu' ? bon : 1 - bon;
    return { t: 'ecoute', vue: 'son', timbre: timbre, bpm: 90, quoi: quoi, bon: bon, options: [0, 1].map(function (i) { return { air: [{ m: i === hautEn ? h : bas, d: 2 }] }; }),
      dit: quoi === 'aigu' ? 'Écoute les deux bulles. Laquelle est la plus aiguë, comme la souris' + NB + '?' : 'Écoute les deux bulles. Laquelle est la plus grave, comme l’ours' + NB + '?',
      guide: quoi === 'aigu' ? 'souris' : 'ours',
      aide: quoi === 'aigu' ? 'Celle-là est plus grave. Cherche le son le plus fin.' : 'Celle-là est plus aiguë. Cherche le son le plus gros.', apres: quoi === 'aigu' ? 'Oui, c’est la plus aiguë' + NB + '!' : 'Oui, c’est la plus grave' + NB + '!' };
  }
  return [etage(0), etage(1), etage(2, true), deux(un(r, [14, 17]), 'aigu', 'guitare'), deux(un(r, [9, 12]), 'grave', 'accordeon')];
};
M.FORT = 1; M.DOUX = 0.17;
G.fort = function (r) {
  var s = alterne(r, 3, 'fort', 'doux'), p = melange(r, PHRASES), tb = melange(r, ['boite', 'accordeon', 'xylo']);
  var l = s.map(function (x, k) {
    return { t: 'choix', vue: 'chat', air: p[k], bpm: 132, timbre: tb[k], vol: x === 'fort' ? M.FORT : M.DOUX, bon: x === 'fort' ? 0 : 1,
      options: [{ img: 'chatReveil', txt: 'fort', dit: 'Fort' }, { img: 'chatDort', txt: 'doux', dit: 'Doux' }],
      dit: k ? 'Et maintenant, c’est fort ou c’est doux' + NB + '?' : 'La boîte joue près du chat. Si c’est fort, il se réveille. Si c’est doux, il dort. Écoute' + NB + '!',
      aide: x === 'fort' ? 'La boîte joue fort' + NB + ': le chat se réveille.' : 'La boîte joue tout doucement' + NB + ': le chat dort.', apres: x === 'fort' ? 'Oui, c’est fort' + NB + '! Le chat ouvre les yeux.' : 'Oui, c’est doux. Chut, le chat dort.' };
  });
  ['doux', 'fort'].forEach(function (x, k) {
    var bon = Math.floor(r() * 2);
    l.push({ t: 'ecoute', vue: 'force', air: p[3 + k], bpm: 132, timbre: 'boite', quoi: x, bon: bon, guide: x === 'doux' ? 'chatDort' : 'chatReveil',
      options: [0, 1].map(function (i) { return { air: p[3 + k], vol: (i === bon) === (x === 'doux') ? M.DOUX : M.FORT }; }),
      dit: x === 'doux' ? 'Le chat a sommeil. Écoute les deux mélodies et choisis la plus douce.' : 'C’est l’heure du goûter' + NB + '! Pour réveiller le chat, choisis la plus forte.',
      aide: x === 'doux' ? 'Celle-là est forte. L’autre est plus douce.' : 'Celle-là est douce. L’autre est plus forte.', apres: x === 'doux' ? 'Bonne nuit, petit chat' + NB + '!' : 'Bonjour, petit chat' + NB + '!' });
  });
  return l;
};
M.VITE = 200; M.LENT = 72;
G.vite = function (r) {
  var s = alterne(r, 2, 'vite', 'lent'), p = melange(r, PHRASES), bon = Math.floor(r() * 2);
  var l = s.map(function (x, k) {
    return { t: 'choix', vue: 'danse', air: p[k], bpm: x === 'vite' ? M.VITE : M.LENT, timbre: 'boite', bon: x === 'vite' ? 1 : 0,
      options: [{ img: 'tortue', txt: 'lentement', dit: 'Lentement, comme la tortue' }, { img: 'lievre', txt: 'vite', dit: 'Vite, comme le lièvre' }],
      dit: k ? 'Et là, la souris danse vite, ou lentement' + NB + '?' : 'La souris danse sur la musique. Elle va lentement, comme la tortue, ou vite, comme le lièvre' + NB + '?',
      aide: x === 'vite' ? 'Les notes se dépêchent' + NB + ': c’est vite, comme le lièvre.' : 'Les notes prennent leur temps' + NB + ': c’est lent, comme la tortue.', apres: x === 'vite' ? 'Oui, ça va vite' + NB + '!' : 'Oui, c’est lent.' };
  });
  l.push({ t: 'ecoute', vue: 'temps', timbre: 'xylo', quoi: 'vite', bon: bon, guide: 'lievre', options: [0, 1].map(function (i) { return { air: p[2], bpm: i === bon ? 190 : 84 }; }),
    dit: 'Voici deux fois la même mélodie. Laquelle va le plus vite' + NB + '?', aide: 'Celle-là est plus lente. Écoute l’autre' + NB + '!', apres: 'Oui, c’est la mélodie du lièvre' + NB + '!' });
  l.push({ t: 'manivelle', but: 'lent', n: 8, dit: 'À toi de tourner la manivelle' + NB + '! Fais jouer la boîte lentement, comme la tortue.', apres: 'Bravo' + NB + '! Tout doucement, sans se presser.' });
  l.push({ t: 'manivelle', but: 'vite', n: 12, dit: 'Maintenant, tourne vite, comme le lièvre' + NB + '!', apres: 'Quelle vitesse' + NB + '! Le lièvre est content.' });
  return l;
};
G.monte = function (r) {
  var s = alterne(r, 3, 'monte', 'descend'), bon = Math.floor(r() * 2), F = [['do', 'mi', 'sol', 'do+'], ['do', 'ré', 'mi', 'sol', 'la'], ['mi', 'sol', 'la', 'do+'], ['do', 'ré', 'mi', 'sol', 'la', 'do+']];
  function ligne(sens, f) { var a = f.map(function (x, i) { return { m: M.midi(x), d: 1 }; }); if (sens === 'descend') a.reverse(); a[a.length - 1].d = 2; return a; }
  var f = melange(r, F);
  var l = s.map(function (x, k) {
    return { t: 'choix', vue: 'ruban', air: ligne(x, k === 0 ? F[3] : f[k]), bpm: 116, timbre: ['boite', 'flute', 'xylo'][k], bon: x === 'monte' ? 0 : 1,
      options: [{ img: 'ballon', txt: 'ça monte', dit: 'Ça monte, comme le ballon' }, { img: 'toboggan', txt: 'ça descend', dit: 'Ça descend, comme le toboggan' }],
      dit: k ? 'Et celle-ci, elle monte ou elle descend' + NB + '?' : 'Écoute la mélodie. Elle monte, comme le ballon' + NB + '? Ou elle descend, comme sur le toboggan' + NB + '?',
      aide: x === 'monte' ? 'Les notes sont de plus en plus aiguës' + NB + ': ça monte.' : 'Les notes sont de plus en plus graves' + NB + ': ça descend.', apres: x === 'monte' ? 'Oui, ça monte' + NB + '! Hop, dans le ciel.' : 'Oui, ça descend' + NB + '! Et zou.' };
  });
  l.push({ t: 'ecoute', vue: 'ruban', timbre: 'boite', bpm: 116, quoi: 'descend', bon: bon, guide: 'toboggan', options: [0, 1].map(function (i) { return { air: ligne(i === bon ? 'descend' : 'monte', F[1]) }; }),
    dit: 'Écoute les deux mélodies. Laquelle descend, comme sur le toboggan' + NB + '?', aide: 'Celle-là monte. Écoute l’autre' + NB + '!', apres: 'Oui, celle-là descend' + NB + '!' });
  var g = [60, 67, 74, 81], ordre; do { ordre = melange(r, g); } while (ordre.join() === g.join() || ordre.join() === g.slice().reverse().join());
  l.push({ t: 'peigne', vue: 'escalier', timbre: 'boite', bpm: 116, lames: ordre, air: g.map(function (m) { return { m: m, d: 1 }; }),
    dit: 'Fais monter la mélodie' + NB + '! Touche les lames, de la plus grave à la plus aiguë. La plus longue est la plus grave.', aide: 'Cherche d’abord la plus longue, elle fait le son le plus grave.', aide2: 'Pas encore celle-là. Cherche la lame juste un peu plus courte.', apres: 'Bravo, ta mélodie monte jusqu’en haut' + NB + '!' });
  return l;
};
G.pareil = function (r) {
  function manche(sons, dit, apres) {
    var t; do { t = melange(r, sons.concat(sons).map(function (_, i) { return i % sons.length; })); } while (sons.length === 2 && t[0] === t[1] && r() < 0.7);
    return { t: 'paires', sons: sons, tiroirs: t, dit: dit, apres: apres, aide: 'Ces deux-là sont différents. Écoute encore' + NB + '!' };
  }
  var tb = melange(r, [['boite', 84], ['accordeon', 60], ['guitare', 55], ['xylo', 79], ['flute', 81]].filter(function (x) { return x[0] !== 'flute'; }));
  var a = un(r, [M.air('do sol'), M.air('do do+')]), b = a.slice().reverse().map(function (n) { return { m: n.m, d: 1 }; });
  return [
    manche([{ timbre: tb[0][0], air: [{ m: tb[0][1], d: 2 }] }, { timbre: tb[1][0], air: [{ m: tb[1][1], d: 2 }] }], 'Chaque tiroir cache un son. Touche deux tiroirs, et trouve ceux qui font pareil.', 'Oui' + NB + '! Tu as trouvé tous les jumeaux.'),
    manche([{ timbre: 'xylo', air: a }, { timbre: 'xylo', air: b }], 'Maintenant, ce sont de petites mélodies. Trouve les deux pareilles.', 'Quelles bonnes oreilles' + NB + '!'),
    manche([60, 69, 79].map(function (m) { return { timbre: 'boite', air: [{ m: m, d: 2 }] }; }), 'Six tiroirs' + NB + '! Écoute bien, et trouve toutes les paires.', 'Bravo' + NB + '! Tous les tiroirs sont ouverts.')
  ];
};
G.bulles = function () {
  return [
    { t: 'bulles', n: 4, notes: PENTA.slice(0, 5), timbre: 'boite', bpm: 116, dit: 'Fabrique ta mélodie' + NB + '! Touche une bulle de couleur, elle se pose sur le ruban. Il faut quatre bulles.', apres: 'Voilà ta première mélodie' + NB + '! Elle est jolie.' },
    { t: 'bulles', n: 6, notes: PENTA.slice(0, 5), timbre: 'flute', bpm: 126, dit: 'Encore une' + NB + '! Six bulles, dans l’ordre que tu veux. C’est la flûte qui jouera.', apres: 'Bravo' + NB + '! La flûte aime beaucoup ta mélodie.' },
    { t: 'bulles', n: 8, notes: PENTA, timbre: 'boite', bpm: 138, danse: true, garder: true, dit: 'Et maintenant, une grande mélodie de huit bulles, pour faire danser la souris.', apres: 'Quelle belle danse' + NB + '! Ta mélodie est maintenant dans la boîte.' }
  ];
};

/* ── 7 ans ── */
M.EXTRAITS = [                                // de petits bouts d'airs connus à rejouer
  { nom: 'Frère Jacques', air: M.air('do ré mi do') }, { nom: 'Au clair de la lune', air: M.air('do do do ré mi:2 ré:2') },
  { nom: 'J’ai du bon tabac', air: M.air('do ré mi do ré:2') }, { nom: 'Ah' + NB + '! vous dirai-je, maman', air: M.air('do do sol sol la la sol:2') }
];
G.echo = function (r) {
  var x = un(r, M.EXTRAITS);
  function m(air, lames, dit, apres) { return { t: 'peigne', vue: 'modele', timbre: 'boite', bpm: 108, lames: lames, air: air, dit: dit, aide: 'Pas celle-là. Réécoute' + NB + ': la note suivante est-elle plus haute ou plus basse' + NB + '?', apres: apres }; }
  return [
    m(marche(r, MAJEUR.slice(0, 3), 3), MAJEUR.slice(0, 3), 'Écoute les trois notes, puis rejoue-les sur les lames du peigne.', 'Exactement' + NB + '!'),
    m(marche(r, PENTA.slice(0, 4), 4), PENTA.slice(0, 4), 'Quatre notes, à présent. Écoute jusqu’au bout, puis rejoue.', 'Oui' + NB + '! Tes oreilles et tes doigts travaillent ensemble.'),
    m(x.air, MAJEUR.slice(0, 6), 'Voici le début d’un air connu. Rejoue-le' + NB + '!', 'Tu l’as reconnu' + NB + '? C’est «' + NB + x.nom + NB + '».'),
    m(marche(r, MAJEUR.slice(0, 5), 5), MAJEUR.slice(0, 5), 'Cinq notes. Astuce' + NB + ': chante-les dans ta tête avant de jouer.', 'Très bien' + NB + '! Chanter dans sa tête aide à retenir.'),
    m(marche(r, MAJEUR, 6), MAJEUR, 'Le grand écho' + NB + ': six notes, et tout le peigne' + NB + '!', 'Bravo' + NB + '! Tu sais rejouer une mélodie à l’oreille.')
  ];
};
// remplace une note par une autre, d'au moins « min » demi-tons, différente de ses voisines
M.bouge = function (r, air, g, min, max) {
  var essais = [];
  air.forEach(function (n, i) {
    if (i === 0) return;
    g.forEach(function (m) { var e = Math.abs(m - n.m); if (e >= min && e <= max && (!air[i - 1] || air[i - 1].m !== m) && (!air[i + 1] || air[i + 1].m !== m)) essais.push([i, m]); });
  });
  if (!essais.length) return null;
  var c = un(r, essais), b = air.map(function (n, i) { return { m: i === c[0] ? c[1] : n.m, d: n.d }; });
  return { i: c[0], air: b };
};
G.intrus = function (r) {
  function m(air, g, min, max, dit) {
    var b = M.bouge(r, air, g, min, max), haut = b.air[b.i].m > air[b.i].m;
    return { t: 'intrus', timbre: 'boite', bpm: 104, air: air, copie: b.air, bon: b.i, dit: dit, aide: 'Cette note-là n’a pas bougé. Compare encore les deux mélodies.', apres: 'Oui' + NB + '! La note ' + (b.i + 1) + ' est devenue plus ' + (haut ? 'aiguë' : 'grave') + '.' };
  }
  return [
    m(marche(r, PENTA, 4), PENTA, 5, 12, 'Écoute la mélodie du haut, puis sa copie. Une seule note a changé. Laquelle' + NB + '?'),
    m(marche(r, PENTA, 5), PENTA, 4, 9, 'Cinq notes, et toujours une seule qui a bougé.'),
    m(M.air('do ré mi do mi sol'), PENTA, 3, 7, 'Attention, les notes se ressemblent davantage.'),
    m(marche(r, MAJEUR, 6), MAJEUR, 3, 5, 'Dernière enquête' + NB + ': six notes, une seule a bougé.')
  ];
};
// Une phrase « rentre à la maison » quand elle finit sur la tonique. Les autres notes proposées n'appartiennent pas à l'accord de repos.
M.PHRASES_MAISON = [
  [{ air: M.air('do ré mi fa sol fa mi ré do:2'), ton: 72 }, { air: M.air('sol la sol mi fa ré do:2'), ton: 72 }],
  [{ air: M.air('do mi sol mi fa mi ré:2'), ton: 72 }, { air: M.air('do ré mi do fa mi ré:2'), ton: 72 }, { air: M.air('do mi sol la sol la si:2'), ton: 72 }]
];
M.FINS = [
  [{ air: M.air('do ré mi fa sol fa mi ré do:2'), ton: 72, autres: notes('fa la') }, { air: M.air('do mi sol mi fa mi ré do:2'), ton: 72, autres: notes('fa la') }],
  [{ air: M.air('do ré mi do ré:2 ré mi fa:2 sol:2 do:2'), ton: 72, autres: notes('ré la'), nom: 'J’ai du bon tabac' }, { air: M.air('do do sol sol la la sol:2 fa fa mi mi ré ré do:2'), ton: 72, autres: notes('fa la'), nom: 'Ah' + NB + '! vous dirai-je, maman' }],
  [{ air: M.air('fa sol la do+ sib la sol fa:2'), ton: 77, autres: notes('sol sib') }, { air: M.air('sol si ré+ si la fa# la sol:2'), ton: 79, autres: notes('la do+') }]
];
G.maison = function (r) {
  var l = melange(r, [0, 1]).map(function (k, i) {
    var x = un(r, M.PHRASES_MAISON[k]);
    return { t: 'choix', vue: 'ruban', air: x.air, ton: x.ton, bpm: 112, timbre: 'boite', bon: k,
      options: [{ img: 'maison', txt: 'Elle est rentrée', dit: 'Elle est rentrée à la maison' }, { img: 'chemin', txt: 'Elle est encore en route', dit: 'Elle est encore en route' }],
      dit: i ? 'Et celle-ci' + NB + '? Est-elle rentrée, ou encore en route' + NB + '?' : 'Une mélodie part de sa maison, la note où elle se repose. Écoute la fin' + NB + ': est-elle rentrée' + NB + '?',
      aide: k ? 'La dernière note reste en l’air, elle attend une suite.' : 'La dernière note est celle de la maison' + NB + ': la mélodie se repose.', apres: k ? 'Oui, elle reste en l’air. On a envie d’entendre la suite.' : 'Oui, elle est rentrée et se repose.' };
  });
  M.FINS.forEach(function (t, i) {
    var x = un(r, t), o = melange(r, [x.ton].concat(x.autres));
    l.push({ t: 'fin', air: x.air, ton: x.ton, bpm: 112, timbre: 'boite', bon: o.indexOf(x.ton), options: o,
      dit: ['Il manque la dernière note. Essaie les bulles' + NB + ': laquelle ramène la mélodie à la maison' + NB + '?', 'Celle-ci est connue. Quelle note la ramène à la maison' + NB + '?', 'Ici, la maison a déménagé' + NB + '! Elle est toujours là où la mélodie a commencé.'][i],
      aide: 'La mélodie reste en l’air. Cherche la note où elle se repose.', apres: x.nom ? 'Oui' + NB + '! C’est «' + NB + x.nom + NB + '», bien rentré à la maison.' : i === 2 ? 'Oui' + NB + '! Cette fois, la maison était la note ' + M.nom(x.ton) + '.' : 'Oui' + NB + '! Elle est à la maison, on sent que c’est fini.' });
  });
  return l;
};
// La bonne réponse commence comme la question ET finit à la maison (do). Une autre finit ailleurs, la dernière commence autrement.
M.DIALOGUES = [
  { q: 'do ré mi sol la sol ré:2', ok: 'do ré mi sol mi ré do:2', ailleurs: 'do ré mi sol la si sol:2', autre: 'sol la sol mi mi ré do:2' },
  { q: 'sol mi sol mi fa mi ré:2', ok: 'sol mi sol mi fa ré do:2', ailleurs: 'sol mi sol mi fa la sol:2', autre: 'do ré do ré mi ré do:2' },
  { q: 'do mi sol do+ la fa ré:2', ok: 'do mi sol do+ sol mi do:2', ailleurs: 'do mi sol do+ si la si:2', autre: 'la fa la fa mi ré do:2' },
  { q: 'mi fa sol sol la sol ré:2', ok: 'mi fa sol sol fa ré do:2', ailleurs: 'mi fa sol sol la si la:2', autre: 'do+ la do+ la sol mi do:2' },
  { q: 'mi mi fa sol sol fa mi ré do do ré mi mi:1.5 ré:0.5 ré:2', ok: 'mi mi fa sol sol fa mi ré do do ré mi ré:1.5 do:0.5 do:2', ailleurs: 'mi mi fa sol sol fa mi ré do do ré mi fa:1.5 sol:0.5 sol:2', autre: 'do+ la sol mi do+ la sol mi fa ré mi do ré:1.5 do:0.5 do:2', nom: 'l’hymne à la joie, de Beethoven' }
].map(function (d) { return { q: M.air(d.q), ok: M.air(d.ok), ailleurs: M.air(d.ailleurs), autre: M.air(d.autre), nom: d.nom }; });
G.reponse = function (r) {
  var d = melange(r, [0, 1, 2, 3]).slice(0, 2).concat(4);
  var l = d.map(function (k, i) {
    var x = M.DIALOGUES[k], o = melange(r, ['ok', 'ailleurs', 'autre']);
    if (i === 0) o = o.filter(function (y) { return y !== 'autre'; });
    return { t: 'ecoute', vue: 'ruban', question: x.q, ton: 72, timbre: 'boite', bpm: i === 2 ? 144 : 120, quoi: 'reponse', bon: o.indexOf('ok'), sortes: o, options: o.map(function (y) { return { air: x[y], sorte: y }; }),
      dit: ['La boîte pose une question, qui reste en l’air. La bonne réponse commence pareil, mais finit à la maison, sur do.', 'Attention, trois réponses' + NB + '! La bonne commence comme la question, et finit à la maison.', 'Une question célèbre. Cherche la réponse qui commence pareil et rentre à la maison.'][i],
      aides: { ailleurs: 'Elle commence bien, mais elle finit en l’air, pas à la maison.', autre: 'Elle finit à la maison, mais elle ne commence pas comme la question.' }, aide: '',
      apres: x.nom ? 'Oui' + NB + '! C’est ' + x.nom + '.' : 'Oui' + NB + '! Le même début, et un retour à la maison.' };
  });
  l.push({ t: 'bulles', n: 5, notes: MAJEUR.slice(0, 6), question: M.DIALOGUES[d[0]].q, regle: 'maison', ton: 72, timbre: 'boite', bpm: 120, dit: 'À toi de répondre' + NB + '! Invente cinq notes. Une seule règle' + NB + ': finis à la maison, sur do.', aide: 'Ta réponse reste en l’air. Touche la dernière bulle pour l’enlever, et finis sur do.', apres: 'Quel beau dialogue' + NB + '! C’est toi qui as inventé la réponse.' });
  return l;
};
M.AIR_HUMEUR = [M.air('do mi sol mi la sol mi:2 fa la sol mi ré mi do:2'), M.air('sol mi do mi sol la sol:2 la sol fa mi ré mi do:2')];
// les trois réglages de l'air : r = { vite, clair, haut } (vrai ou faux)
M.regler = function (air, r) { var a = r.clair ? air : M.mineur(air); return { air: M.transpose(a, r.haut ? 0 : -12), bpm: r.vite ? 190 : 84 }; };
G.humeur = function (r) {
  var a = melange(r, M.AIR_HUMEUR), v = r() < 0.5, h = r() < 0.5, clair = r() < 0.5;
  function change(cle, sens, k) {
    var base = { vite: cle === 'vite' ? !sens : true, clair: true, haut: cle === 'haut' ? !sens : true }, apr = { vite: base.vite, clair: true, haut: base.haut }; apr[cle] = sens;
    var o = [{ img: 'lievre', txt: 'plus vite', q: 'vite', s: true }, { img: 'tortue', txt: 'plus lent', q: 'vite', s: false }, { img: 'souris', txt: 'plus aigu', q: 'haut', s: true }, { img: 'ours', txt: 'plus grave', q: 'haut', s: false }], bon = -1;
    o.forEach(function (x, i) { if (x.q === cle && x.s === sens) bon = i; });
    return { t: 'choix', vue: 'deux', air: a[k], timbre: 'xylo', un: base, deux: apr, options: o, bon: bon, dit: k ? 'Encore le même air, deux fois. Cette fois, qu’est-ce qui a changé' + NB + '?' : 'Voici un air, joué deux fois. La deuxième fois, qu’est-ce qui a changé' + NB + '?', aide: 'Compare encore la vitesse, puis la hauteur.', apres: 'Oui, la deuxième fois, c’est ' + o[bon].txt + '.' };
  }
  var but; do { but = { vite: r() < 0.5, clair: r() < 0.5, haut: r() < 0.5 }; } while (but.vite && but.clair && but.haut);
  return [
    change('vite', v, 0), change('haut', h, 1),
    { t: 'ecoute', vue: 'mode', timbre: 'guitare', bpm: 112, quoi: 'mode', bon: clair ? 0 : 1, melange: false, options: [{ air: a[0], img: 'soleil', nom: 'version claire (majeure)' }, { air: M.mineur(a[0]), img: 'lune', nom: 'version sombre (mineure)' }], mystere: { air: clair ? a[0] : M.mineur(a[0]) },
      dit: 'Écoute les deux couleurs du même air' + NB + ': soleil, en majeur, ou lune, en mineur. Puis écoute l’air mystère. Lequel est-ce' + NB + '?', aide: 'Ce n’est pas la même couleur. Réécoute l’air mystère, puis compare.', apres: clair ? 'Oui, c’était la couleur soleil' + NB + ': le mode majeur.' : 'Oui, c’était la couleur lune' + NB + ': le mode mineur.' },
    { t: 'leviers', air: a[1], timbre: 'guitare', but: but, dit: 'Tu es aux commandes' + NB + '! Règle les trois leviers comme sur le modèle, puis valide.', aide: 'Un levier n’est pas comme sur le modèle. Compare les images.', apres: 'C’est exactement ça' + NB + '!' },
    { t: 'leviers', air: a[0], timbre: 'boite', but: null, dit: 'Maintenant, choisis une humeur, et règle l’air pour qu’il lui ressemble, à ton avis. Il n’y a pas de mauvaise réponse.', apres: 'C’est ta façon de l’entendre. Une autre personne ferait peut-être autrement, et c’est très bien.' }
  ];
};
M.HUMEURS = [{ id: 'joyeux', nom: 'joyeux' }, { id: 'triste', nom: 'triste' }, { id: 'calme', nom: 'calme' }, { id: 'mystere', nom: 'mystérieux' }];
M.CHANSONS = [                                // couplets et refrains composés pour ce jeu
  { A: M.air('do mi sol mi fa mi ré:2'), B: M.air('do+ do+ la:2 sol sol mi:2') },
  { A: M.air('do ré mi fa sol fa ré:2'), B: M.air('do+ sol do+ sol la la sol:2') },
  { A: M.air('mi:2 ré:2 do ré mi:2'), B: M.air('sol sol la la si si do+:2') }
];
G.forme = function (r) {
  var c = melange(r, M.CHANSONS), f = alterne(r, 2, 'A', 'B');
  function m(parties, ordre, dit, apres, bpm, noms) { return { t: 'forme', parties: parties, ordre: ordre.split(''), timbre: 'boite', bpm: bpm || 160, noms: noms || ['couplet', 'refrain'], dit: dit, aide: 'Écoute la partie qui clignote, et compare avec A et B.', apres: apres }; }
  return [
    m(c[0], f.join(''), 'Voici le couplet, A, puis le refrain, B. La boîte rejoue deux parties. Lesquelles' + NB + '?', 'Oui' + NB + '! Tu reconnais le couplet et le refrain.'),
    m(M.AIRS.lune, 'AABA', 'Un air connu, en quatre phrases. Range les parties A et B dans l’ordre où tu les entends.', 'C’est «' + NB + 'Au clair de la lune' + NB + '»' + NB + ': A, A, B, A.', 210, ['partie A', 'partie B']),
    m(c[1], un(r, ['ABAB', 'BABA', 'ABBA', 'BAAB']), 'Une chanson entière' + NB + '! Quand entends-tu le couplet, quand entends-tu le refrain' + NB + '?', 'Bravo' + NB + '! Le refrain est la partie qui revient.'),
    m({ A: M.AIRS.maman.A, B: M.AIRS.maman.B }, 'ABBA', 'Encore un air connu. Retrouve le plan de la chanson.', 'C’est «' + NB + 'Ah' + NB + '! vous dirai-je, maman' + NB + '»' + NB + ': A, B, B, A.', 230, ['partie A', 'partie B']),
    { t: 'plan', parties: c[2], n: 5, timbre: 'boite', bpm: 170, dit: 'Construis ta chanson avec cinq cartes. Un refrain, c’est fait pour revenir' + NB + ': mets-le au moins deux fois.', aide: 'Il faut au moins deux refrains B, et au moins un couplet A.', apres: 'Ta chanson est prête' + NB + '! Le refrain revient, on a envie de la chanter.' }
  ];
};
// Chaque mesure ne contient qu'UNE des trois basses proposées (do, fa, sol) : c'est elle qui va bien dessous.
M.MESURES = { 'do': ['mi do mi:2', 'do mi do:2', 'mi mi do:2'], 'fa': ['fa la fa:2', 'la fa la:2', 'la la fa:2'], 'sol': ['sol si sol:2', 'si sol ré:2', 'ré sol si:2'] };
Object.keys(M.MESURES).forEach(function (k) { M.MESURES[k] = M.MESURES[k].map(M.air); });
M.BASSES = { 'do': 48, 'fa': 53, 'sol': 55 };
M.ACCOMP = {                                  // de quoi accompagner un air en do : [notes graves, temps], sur quatre temps
  rien: { nom: 'sans rien', pas: [] },
  bourdon: { nom: 'bourdon', pas: [[[48, 55], 0, 4]] },
  pompe: { nom: 'pompe', pas: [[[48], 0, 1], [[60, 67], 1, 1], [[55], 2, 1], [[60, 67], 3, 1]] },
  arpege: { nom: 'arpège', pas: [[[48], 0, 1], [[55], 1, 1], [[60], 2, 1], [[55], 3, 1]] }
};
G.basse = function (r) {
  var bon = Math.floor(r() * 2);
  function m(suite, choix, dit) { return { t: 'basse', mesures: suite.map(function (k) { return un(r, M.MESURES[k]); }), suite: suite, choix: choix, timbre: 'boite', bpm: 116, dit: dit, aide: 'Ça frotte' + NB + '! Cherche la basse qui a la même couleur qu’une bulle de la mesure.', apres: suite.length > 2 ? 'Magnifique' + NB + '! La basse soutient toute la mélodie.' : 'Oui' + NB + '! La basse et la mélodie vont bien ensemble.' }; }
  return [
    { t: 'ecoute', vue: 'ruban', timbre: 'boite', bpm: 116, quoi: 'basse', bon: bon, guide: 'ours', options: [0, 1].map(function (i) { return { air: M.AIRS.jacques.notes.slice(0, 8), basse: i === bon ? 'bourdon' : null }; }), dit: 'La basse joue tout en bas, sous la mélodie, comme un gros ours. Dans laquelle l’entends-tu' + NB + '?', aide: 'Ici, la mélodie est toute seule. Cherche les notes graves, tout en bas.', apres: 'Oui' + NB + '! La basse porte la mélodie.' },
    m(un(r, [['do', 'sol'], ['sol', 'do']]), ['do', 'sol'], 'Choisis la basse de chaque mesure. Elle va bien quand la mélodie contient la même note.'),
    m(un(r, [['do', 'fa', 'sol', 'do'], ['do', 'sol', 'fa', 'do'], ['fa', 'do', 'sol', 'do']]), ['do', 'fa', 'sol'], 'Quatre mesures, et trois basses possibles' + NB + ': do, fa ou sol.'),
    { t: 'accomp', air: M.AIRS.jacques.notes, timbre: 'flute', bpm: 126, dit: 'Voici «' + NB + 'Frère Jacques' + NB + '». Essaie les trois accompagnements, et garde celui que tu préfères.', apres: 'Très bon choix' + NB + '! Voilà tout un petit orchestre.' }
  ];
};
G.atelier = function () { return [{ t: 'atelier', dit: '' }]; };
M.manches = function (age, id, r) { return G[id](r); };

/* ───────────── l'atelier : un air de l'enfant ─────────────
   { parts: [[8 rangs ou -1], …], ordre: [numéros de partie], gamme, timbre, tempo, accomp } */
M.PAS = 8; M.TIROIRS = 6; M.TEMPOS = [100, 150, 220]; M.TIMBRES = ['boite', 'flute', 'xylo', 'guitare', 'accordeon'];
M.airVide = function (age) { var v = []; for (var i = 0; i < M.PAS; i++) v.push(-1); return { parts: age === 4 ? [v] : [v, v.slice(), v.slice()], ordre: [0], gamme: 'penta', timbre: 'boite', tempo: 1, accomp: 'rien' }; };
M.airPropre = function (x, age) {             // relit un air gardé : tout ce qui est abîmé est remplacé, rien ne casse
  var v = M.airVide(age), n;
  if (!x || typeof x !== 'object') return null;
  if (M.GAMMES.hasOwnProperty(x.gamme) && age !== 4) v.gamme = x.gamme;
  n = M.GAMMES[v.gamme].notes.length;
  if (!Array.isArray(x.parts)) return null;
  v.parts = v.parts.map(function (p, k) { return p.map(function (_, i) { var y = x.parts[k] && x.parts[k][i]; return y === Math.floor(y) && y >= 0 && y < n ? y : -1; }); });
  if (age !== 4 && Array.isArray(x.ordre)) { v.ordre = x.ordre.filter(function (o) { return o === 0 || o === 1 || o === 2; }).slice(0, 6); if (!v.ordre.length) v.ordre = [0]; }
  if (M.TIMBRES.indexOf(x.timbre) >= 0) v.timbre = x.timbre;
  if (x.tempo === 0 || x.tempo === 1 || x.tempo === 2) v.tempo = x.tempo;
  if (M.ACCOMP.hasOwnProperty(x.accomp)) v.accomp = x.accomp;
  return M.compteNotes(v) ? v : null;
};
M.compteNotes = function (a) { return a.parts.reduce(function (s, p) { return s + p.filter(function (x) { return x >= 0; }).length; }, 0); };
// les notes d'une partie : chaque note tient jusqu'à la suivante (deux temps au plus)
M.partie = function (a, k) {
  var g = M.GAMMES[a.gamme].notes, r = [];
  a.parts[k].forEach(function (x, i) { r.push({ m: x < 0 ? null : g[x], d: 1, i: i }); });
  return r;
};
M.propose = function (r, a) {                 // une idée de Picot : une petite marche qui rentre à la maison
  var g = M.GAMMES[a.gamme].notes, s = marche(r, g, 7, 0).map(function (n) { return g.indexOf(n.m); });
  return [s[0], s[1], s[2], s[3], s[4], s[5], s[6], -1];
};
M.GRADES = {
  4: [[0, 'Petite oreille'], [2, 'Oreille curieuse'], [4, 'Oreille fine'], [6, 'Oreille magique']],
  7: [[0, 'Oreille débutante'], [2, 'Bonne oreille'], [4, 'Oreille fine'], [6, 'Oreille d’artiste'], [8, 'Oreille de maestro']]
};
if (typeof module !== 'undefined' && module.exports) module.exports = M; else racine.Melodies = M;
})(typeof window !== 'undefined' ? window : this);
