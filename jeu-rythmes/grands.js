// Le carnaval des rythmes : la série la plus difficile (9), chargée après donnees.js.
// Contretemps, triolets, noire pointée, mesures à 3 et 5 temps, mesure à 6/8, dictée, deux mains, boucle en 3-3-2.
// Dans la mesure à 6/8, un « temps » est une noire pointée : il se coupe en trois croches (figures x, y, z, w).
(function (racine) {
'use strict';
var R = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Rythmes;
var NB = '\u00a0', T1 = 1 / 3, T2 = 2 / 3, melange = R.melange, FAB = R.FAB, P = {};
function un(t, h) { return t[Math.floor(h() * t.length)]; }
R.RESERVE9 = P;

/* ───────────── les nouvelles figures ───────────── */
function fig(id, nom, court, temps, coups, tenue, dit, pluriel) { R.FIG[id] = { id: id, nom: nom, court: court, temps: temps, coups: coups, tenue: tenue, dit: dit, pluriel: pluriel }; }
fig('d', 'le demi-soupir et la croche', 'demi-soupir, croche', 1, [0.5], [0.5], 'chut-ti', true);
fig('t', 'le triolet', 'triolet', 1, [0, T1, T2], [T1, T1, T1], 'tri-o-let');
fig('p', 'la noire pointée et la croche', 'noire pointée, croche', 2, [0, 1.5], [1.5, 0.5], 'ta-a-ti', true);
fig('x', 'les trois croches', 'trois croches', 1, [0, T1, T2], [T1, T1, T1], 'ti-ti-ti', true);
fig('y', 'la noire et la croche', 'noire, croche', 1, [0, T2], [T2, T1], 'ta-ti', true);
fig('z', 'la noire pointée', 'noire pointée', 1, [0], [1], 'ta');
fig('w', 'la blanche pointée', 'blanche pointée', 2, [0], [2], 'ta-a');
R.IDS9 = ['d', 't', 'p', 'x', 'y', 'z', 'w'];
R.HUIT = ['z', 'x', 'y', 'w'];                             // les cartes de la mesure à 6/8
function dit(s) { return '«' + NB + s + NB + '»'; }
R.DECRIT.d = 'D’abord un petit silence, puis une croche entre deux temps' + NB + ': ' + dit('chut-ti') + '. En tout, 1 temps.';
R.DECRIT.t = 'Le triolet a trois notes égales et un petit 3 au-dessus. À trois, elles durent 1 temps' + NB + ': ' + dit('tri-o-let') + '.';
R.DECRIT.p = 'Le point allonge la noire de la moitié' + NB + ': 1 temps et demi, puis la croche. En tout, 2 temps' + NB + ': ' + dit('ta-a-ti') + '.';
R.ECRIT.d = 'un demi-soupir et une croche' + NB + ': un silence, puis un son entre les temps'; R.ECRIT.t = 'un triolet' + NB + ': trois sons égaux dans un temps'; R.ECRIT.p = 'une noire pointée et une croche' + NB + ': un son long, un son court';

/* ───────────── les chars ───────────── */
R.ACT[9] = [
  { id: 'contretemps', nom: 'Entre les temps' },
  { id: 'figures2', nom: 'Figures de maître' },
  { id: 'completer2', nom: 'Le compte est bon' },
  { id: 'triolets', nom: 'Le triolet' },
  { id: 'valse', nom: 'La valse' },
  { id: 'sixhuit', nom: 'Six croches' },
  { id: 'dictee2', nom: 'Grande dictée' },
  { id: 'mains2', nom: 'Mains de batteur' },
  { id: 'boucle2', nom: 'La boucle 3-3-2' }
];

/* ───────────── les réserves ───────────── */
P.contretemps = [{ bpm: 63, bete: 'ours', guide: true }, { bpm: 76, bete: 'grenouille' }, { bpm: 84, bete: 'lapin', cache: [4, 4] }];
P.contreLire = [['n', 'd', 'n', 'd'], ['d', 'n', 'd', 'n'], ['n', 'n', 'd', 'd'], ['d', 'd', 'n', 'n'], ['c', 'd', 'd', 'n'], ['d', 'd', 'd', 'n']];
P.triolets = [
  [['t', 'n', 'n', 'n'], ['n', 't', 'n', 'n'], ['n', 'n', 't', 'n']],
  [['t', 'n', 't', 'n'], ['n', 't', 'b'], ['t', 't', 'b']],
  [['c', 't', 'n', 'n'], ['n', 'c', 't', 'n'], ['t', 'c', 'n', 'n'], ['c', 'n', 't', 'n']]
];
P.valse = [
  [['n', 'n', 'n'], ['b', 'n'], ['n', 'b'], ['n', 'c', 'c']],
  [['p', 'n'], ['c', 'n', 'c'], ['n', 'p'], ['c', 'c', 'n']],
  [['n', 'd', 'n'], ['t', 'n', 'n'], ['p', 'c'], ['n', 'd', 'd']]
];
P.huit = [[['z', 'x'], ['x', 'z'], ['z', 'y']], [['y', 'y'], ['y', 'z'], ['y', 'x'], ['x', 'y']]];
P.chiffres = {                                             // à gauche le chiffrage ; chaque mesure remplit exactement la sienne
  '2/4': [['c', 'c'], ['n', 'c'], ['p'], ['t', 'n']], '3/4': [['c', 'c', 'c'], ['n', 'c', 'n'], ['p', 'n'], ['b', 'c']], '4/4': [['p', 'b'], ['c', 'n', 'c', 'n'], ['n', 'n', 'p'], ['t', 'n', 'b']], '6/8': [['x', 'x'], ['y', 'y'], ['z', 'x'], ['x', 'y']]
};
P.completer = [
  [{ temps: 3, avant: ['n'], apres: [], trou: 2, cartes: 1 }, { temps: 4, avant: ['p'], apres: [], trou: 2, cartes: 1 }],
  [{ temps: 2, avant: ['x'], apres: [], trou: 1, cartes: 0, huit: true }, { temps: 2, avant: [], apres: ['y'], trou: 1, cartes: 0, huit: true }],
  [{ temps: 4, avant: ['t'], apres: ['n'], trou: 2, cartes: 2 }, { temps: 4, avant: ['n'], apres: ['c'], trou: 2, cartes: 2 }, { temps: 3, avant: ['t'], apres: [], trou: 2, cartes: 2 }],
  [{ temps: 2, avant: [], apres: [], trou: 2, cartes: 2, huit: true }, { temps: 2, avant: [], apres: [], trou: 2, cartes: 1, huit: true }],
  [{ temps: 4, avant: ['c'], apres: [], trou: 3, cartes: 2 }, { temps: 4, avant: [], apres: ['t'], trou: 3, cartes: 2 }, { temps: 4, avant: [], apres: [], trou: 4, cartes: 2 }, { temps: 4, avant: [], apres: [], trou: 4, cartes: 3 }]
];
P.dictee = [
  [['t', 'n', 'n', 'n'], ['n', 'n', 't', 'n'], ['n', 'd', 'n', 'n'], ['n', 't', 'b']],
  [['c', 'n', 't', 'n'], ['t', 'c', 'n', 's'], ['n', 'd', 'c', 'n'], ['d', 'd', 'b'], ['b', 't', 'n']],
  [['t', 'd', 'n', 'n'], ['d', 't', 'n', 's'], ['c', 't', 'd', 'n'], ['t', 's', 'c', 'n'], ['n', 'd', 't', 'n']]
];
P.mains = [
  [{ g: [0, 1, 2, 3], d: [0.5, 1.5, 2.5, 3.5] }],
  [{ g: [0, 2], d: [0.5, 1.5, 2.5, 3.5] }, { g: [0, 1.5, 2], d: [1, 3, 3.5] }],
  [{ g: [0, 1.5, 3], d: [1, 2] }, { g: [0, 1.5, 3], d: [0.5, 2] }],
  [{ g: [0, 2.5], d: [1, 1.5, 3] }, { g: [0, 1.5, 2.5], d: [1, 3] }],
  [{ g: [0, 1.5, 3], d: [0.5, 1, 2, 2.5] }, { g: [0, 1.5, 2.5], d: [0.5, 1, 2, 3] }]
];
P.boucle = [
  { regle: 'troistroisdeux', rang: 'tambour', cases: [0, 3, 6], texte: 'Tambour en 3-3-2' + NB + ': la case 1, puis avance de 3 petites cases, et encore de 3.', voix: 'Le tambour joue en trois, trois, deux. Pose la case un, puis avance de trois petites cases, et encore de trois petites cases.', aide: '3 + 3 + 2 = 8. Le tambour joue sur 1, juste après 2, et sur 4.' },
  { regle: 'contre', rang: 'cloche', cases: [1, 3, 5, 7], texte: 'La cloche joue à contretemps' + NB + ': seulement entre les temps.', voix: 'La cloche joue à contretemps : seulement entre les temps, jamais sur un, deux, trois ou quatre.', aide: 'Jamais sur 1, 2, 3 ou 4' + NB + ': seulement sur les petites cases entre deux.' },
  { regle: 'reponse', rang: 'clave', cases: [2, 7], texte: 'Les claves jouent deux fois' + NB + ': sur le temps 2, et juste après le temps 4.', voix: 'Les claves jouent deux fois : sur le temps deux, et juste après le temps quatre.', aide: 'La case 2, puis la toute dernière petite case.' },
  { regle: 'trous', rang: 'maracas', cases: [1, 2, 4, 5, 7], texte: 'Les maracas bouchent les trous du tambour' + NB + ': partout où il ne joue pas.', voix: 'Les maracas bouchent les trous : elles jouent partout où le tambour ne joue pas.', aide: 'Regarde la ligne du tambour' + NB + ': là où elle est vide, mets une maracas.' },
  { regle: 'libre', rang: '', cases: [], texte: 'À toi' + NB + '! Change ta boucle comme tu veux' + NB + ': au moins 3 instruments et 8 notes.', voix: 'À toi ! Change ta boucle comme tu veux, avec au moins trois instruments et huit notes. Puis fais jouer la fanfare.', aide: 'Il faut au moins 3 instruments et 8 notes.',
    solution: { tambour: [0, 3, 6], clave: [2, 7], maracas: [1, 2, 4, 5, 7], cloche: [1, 5] } }
];

/* ───────────── les défis ───────────── */
function frappe(m, i, plus) {
  var d = { t: 'frappe', mesure: m, temps: R.duree(m), bpm: 66, tol: 0.27, texte: i ? 'Lis la mesure, puis frappe-la après le décompte.' : 'Lis ce rythme, puis frappe-le après le décompte.', voix: 'Lis ce rythme : ' + R.lire(m) + '. Frappe-le après le décompte, en suivant la baguette.' };
  Object.keys(plus || {}).forEach(function (k) { d[k] = plus[k]; }); return d;
}
FAB.contretemps = function (h) {
  var bete = { ours: 'l’ours', grenouille: 'la grenouille', lapin: 'le lapin' }, lus = melange(P.contreLire, h).slice(0, 2);
  return P.contretemps.map(function (p, i) {
    return { t: 'pulsation', contre: true, guide: !!p.guide, bpm: p.bpm, bete: p.bete, nom: '', but: 8, tol: 0.24, cache: p.cache || null, strict: false,
      texte: i === 0 ? 'Le contretemps' + NB + ': l’ours saute sur le temps, et toi tu tapes entre deux sauts.' : p.cache ? 'La musique se cache par moments' + NB + ': continue à taper entre les sauts.' : 'Un peu plus vite' + NB + ': tape toujours entre deux sauts.',
      voix: i === 0 ? 'Voici le contretemps. L’ours saute sur chaque temps. Toi, tape juste au milieu, entre deux sauts. Un, et, deux, et : tape sur les et.' : (p.cache ? 'La musique se cache par moments. ' : 'Un peu plus vite. ') + 'Tape toujours entre deux sauts : regarde ' + bete[p.bete] + '.' };
  }).concat(lus.map(function (m, i) { return frappe(m, i, i ? null : { texte: 'Petit silence, puis croche' + NB + ': la note tombe entre deux temps. Frappe la mesure.' }); }));
};
FAB.triolets = function (h) {
  return [un(P.triolets[0], h)].concat(melange(P.triolets[1], h).slice(0, 2), melange(P.triolets[2], h).slice(0, 2)).map(function (m, i) {
    return frappe(m, i, i ? null : { texte: 'Le triolet' + NB + ': trois notes égales dans un seul temps, ' + dit('tri-o-let') + '. Frappe la mesure.' });
  });
};
function combien(n, i) { return { t: 'choix', genre: 'mes-entendre', rep: String(n), choix: ['3', '4', '5'], temps: n, bpm: 116, texte: 'Le premier temps est fort. Combien de temps dans chaque mesure' + NB + '?', voix: i ? 'Et cette fois, combien de temps dans chaque mesure ?' : 'Le tambour joue fort le premier temps. Compte : la mesure a trois, quatre, ou cinq temps ?' }; }
FAB.valse = function (h) {
  var o = melange([3, un([4, 5], h)], h);
  return [combien(o[0], 0), combien(o[1], 1)].concat(P.valse.map(function (l, i) { return frappe(un(l, h), i, { compte: 3, bpm: 72, texte: i ? 'Encore une mesure de valse. Frappe-la après ' + dit('1, 2, 3') + '.' : 'La valse a 3 temps' + NB + ': le décompte aussi. Frappe la mesure.' }); }));
};
FAB.sixhuit = function (h) {
  var b = melange(['2', '3'], h), c = un(['3/4', '2/4', '4/4'], h);
  function balance(r, i) { return { t: 'choix', genre: 'bal-entendre', rep: r, choix: ['2', '3'], bpm: 60, texte: 'Entre deux coups de tambour, le temps se coupe en 2 ou en 3' + NB + '?', voix: i ? 'Et cette fois, chaque temps se coupe en deux, ou en trois ?' : 'Le tambour joue les temps, les claves les coupent en morceaux égaux. En deux, ou en trois ? Compte tout bas.' }; }
  function chiffre(r) { return { t: 'choix', genre: 'chiffre-lire', rep: r, choix: ['2/4', '3/4', '4/4', '6/8'], mesure: un(P.chiffres[r], h), texte: 'Quels chiffres faut-il écrire au début de cette mesure' + NB + '?', voix: 'Quels chiffres faut-il écrire au début de cette mesure ? En six huit, les croches vont par trois.' }; }
  return [balance(b[0], 0), balance(b[1], 1)].concat(melange([chiffre('6/8'), chiffre(c)], h), P.huit.map(function (l, i) {
    return frappe(un(l, h), i, { huit: true, bpm: 54, texte: i ? 'Encore une mesure à 6/8. Ça balance' + NB + '!' : 'Mesure à 6/8' + NB + ': 2 temps, coupés chacun en 3 croches. Frappe-la.' });
  }));
};
FAB.dictee2 = function (h) {
  return [un(P.dictee[0], h)].concat(melange(P.dictee[1], h).slice(0, 2), melange(P.dictee[2], h).slice(0, 2)).map(function (m, i) {
    return { t: 'ecrire', genre: 'dictee', mesure: m, temps: 4, avant: [], apres: [], trou: 4, cartes: 0, bpm: 63, ids: ['n', 'c', 't', 'd', 'b', 's'],
      texte: 'Dictée' + NB + ': écoute la trompette, puis écris la mesure avec les cartes.', voix: i ? 'Écoute la trompette, puis écris la mesure.' : 'La grande dictée ! Après deux tics, la trompette joue une mesure à quatre temps. Il peut y avoir un triolet, ou une croche entre deux temps.' };
  });
};
FAB.completer2 = function (h) {
  return P.completer.map(function (l) {
    var c = un(l, h), n = c.cartes === 1 ? ' avec une seule carte' : c.cartes ? ' avec exactement ' + ['', '', 'deux', 'trois'][c.cartes] + ' cartes' : '', quoi = c.huit ? 'Mesure à 6/8, donc 2 temps de 3 croches' : 'Mesure à ' + c.temps + ' temps';
    return { t: 'ecrire', genre: 'completer', mesure: null, temps: c.temps, avant: c.avant, apres: c.apres, trou: c.trou, cartes: c.cartes, bpm: c.huit ? 60 : 80, huit: !!c.huit, ids: c.huit ? R.HUIT : ['n', 'c', 'b', 'p'],
      texte: quoi + NB + ': complète-la' + n + '.', voix: (c.huit ? 'Voici une mesure à six huit : deux temps, qui valent trois croches chacun.' : 'Voici une mesure à ' + c.temps + ' temps.') + ' Complète-la' + n + '.' };
  });
};
FAB.mains2 = function (h) {
  return P.mains.map(function (l, i) {
    return { t: 'frappe', mains: un(l, h), temps: 4, bpm: 66, tol: 0.27, texte: i ? 'Tambour à gauche, claves à droite. Regarde bien les petites cases.' : 'La main droite joue à contretemps, entre les coups de la gauche. Suis la baguette.',
      voix: i ? 'Tambour à gauche, claves à droite. Regarde bien les petites cases, entre les temps.' : 'Comme un batteur ! La main gauche joue sur les temps, la main droite entre les temps. Après le décompte, à toi !' };
  });
};
FAB.boucle2 = function () { return P.boucle.map(function (b) { return { t: 'grille', regle: b.regle, rang: b.rang, cases: b.cases, texte: b.texte, voix: b.voix, aide: b.aide, solution: b.solution || null, bpm: 92 }; }); };
FAB.figures2 = function (h) {
  var f = melange(['d', 't', 'p'], h), tous = ['n', 'c', 'd', 't', 'p'];
  function quatre(id) { return melange([id].concat(melange(tous.filter(function (x) { return x !== id; }), h).slice(0, 3)), h); }
  function dure(id) { var F = R.FIG[id]; return 'Combien de temps ' + (F.pluriel ? 'durent ensemble ' : 'dure en tout ') + F.nom; }
  function c(genre, id, texte, voix, plus) { var d = { t: 'choix', genre: genre, rep: id, choix: quatre(id), figure: id, texte: texte, voix: voix }; Object.keys(plus || {}).forEach(function (k) { d[k] = plus[k]; }); return d; }
  function temps(id) { return c('fig-temps', id, dure(id) + NB + '?', dure(id) + ' ?', { rep: String(R.FIG[id].temps), choix: ['1', '2', '3'] }); }
  function entendre(id) { return c('fig-entendre', id, 'La trompette joue une figure après les 2 tics. Laquelle' + NB + '?', 'Après deux tics, la trompette joue une figure. Laquelle ? Écoute bien si le premier son tombe sur le tic, ou juste après.', { bpm: 60 }); }
  return [c('fig-nom', f[0], 'Comment s’appelle cette figure' + NB + '?', 'Comment s’appelle cette figure ?'), temps('p'), c('fig-trouver', f[1], 'Touche ' + R.FIG[f[1]].nom + '.', 'Touche ' + R.FIG[f[1]].nom + '.'),
    entendre(f[2]), c('fig-ecrire', f[0], 'Le perroquet dit ' + dit(R.FIG[f[0]].dit.replace(/-/g, '\u2060-\u2060')) + '. Quelle figure faut-il écrire' + NB + '?', 'Le perroquet dit : ' + { d: 'chut, ti', t: 'tri o let', p: 'taaa, ti' }[f[0]] + '. Quelle figure faut-il écrire ?'), entendre(f[1]), temps(un(['d', 't'], h))];
};

/* ───────────── les explications ───────────── */
R.EXPL = {
  'bal-entendre': function (d, c) { return c === '2' ? 'En 2, on compte «' + NB + '1 et, 2 et' + NB + '». Ici, il y a plus de petits coups entre deux tambours. Écoute encore.' : 'En 3, on compte «' + NB + 'tri-o-let' + NB + '», et ça balance. Ici, il y a moins de petits coups. Écoute encore.'; },
  'chiffre-lire': function (d, c) {
    return d.rep === '6/8' ? 'Regarde les croches' + NB + ': elles vont par trois, sans petit 3 au-dessus. Compte aussi les noires pointées.' : c === '6/8' ? 'En 6/8, les croches vont par trois. Ici, chaque temps vaut une noire' + NB + ': compte les noires.' :
      'Le chiffre du haut dit combien de noires tiennent dans la mesure. Additionne bien toutes les figures.';
  },
  'fig-temps': function (d) { return { d: 'Le demi-soupir vaut un demi-temps, la croche aussi. Ajoute les deux moitiés.', t: 'Les trois notes du triolet se serrent pour tenir dans un seul temps.', p: 'La noire pointée dure 1 temps et demi. Ajoute la croche, un demi-temps.' }[d.figure]; }
};
if (typeof module !== 'undefined' && module.exports) module.exports = R;
})(typeof window !== 'undefined' ? window : globalThis);
