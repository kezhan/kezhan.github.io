// Le carnaval des rythmes : les données et les règles. Tout ce qui est « juste ou faux » en rythme est ici
// (les figures, les mesures, les défis, et la façon de juger une frappe), pour que verifier.js puisse tout relire
// sans ouvrir le jeu (node verifier.js).
//   Rythmes.FIG                 les quatre figures : n (noire), c (deux croches), b (blanche), s (soupir)
//   Rythmes.ACT[age]            la liste des chars (7 à 4 ans, 8 à 7 ans)
//   Rythmes.defis(age, id, g)   les défis d'un char, tirés avec la graine g
//   Rythmes.juger…              les juges : pulsation, écho, frappes sur une partition, boucle
(function (racine) {
'use strict';
var R = {};
var NB = '\u00a0';

/* ───────────── les figures ───────────── */
R.FIG = {
  n: { id: 'n', nom: 'la noire', court: 'noire', temps: 1, coups: [0], tenue: [1], dit: 'ta' },
  c: { id: 'c', nom: 'les deux croches', court: 'deux croches', temps: 1, coups: [0, 0.5], tenue: [0.5, 0.5], dit: 'ti-ti' },
  b: { id: 'b', nom: 'la blanche', court: 'blanche', temps: 2, coups: [0], tenue: [2], dit: 'ta-a' },
  s: { id: 's', nom: 'le soupir', court: 'soupir', temps: 1, coups: [], tenue: [], dit: 'chut' }
};
R.IDS = ['n', 'c', 'b', 's'];
R.duree = function (mesure) { return mesure.reduce(function (s, f) { return s + R.FIG[f].temps; }, 0); };
// les coups d'une suite de figures : [{ t (en temps, depuis le début), dur (tenue du son), i (numéro de la figure) }]
R.coups = function (mesure) {
  var t = 0, liste = [];
  mesure.forEach(function (f, i) {
    R.FIG[f].coups.forEach(function (c, j) { liste.push({ t: t + c, dur: R.FIG[f].tenue[j], i: i }); });
    t += R.FIG[f].temps;
  });
  return liste;
};
R.lire = function (mesure) { return mesure.map(function (f) { return R.FIG[f].dit; }).join(', '); };

/* ───────────── les instruments ───────────── */
R.INSTR = {
  tambour: { nom: 'le tambour', court: 'Tambour' },
  clave: { nom: 'les claves', court: 'Claves' },
  maracas: { nom: 'les maracas', court: 'Maracas' },
  cloche: { nom: 'la cloche', court: 'Cloche' }
};
R.RANGS = ['tambour', 'clave', 'maracas', 'cloche'];      // les quatre lignes de la grille
R.PAS = 8;                                                // huit cases : quatre temps coupés en deux

/* ───────────── les chars ───────────── */
R.ACT = {
  4: [
    { id: 'pulse', nom: 'La danse de l’ours' },
    { id: 'fortdoux', nom: 'Fort ou doux' + NB + '?' },
    { id: 'vitelent', nom: 'Vite ou lent' + NB + '?' },
    { id: 'echo', nom: 'L’écho du perroquet' },
    { id: 'qui', nom: 'Qui a joué' + NB + '?' },
    { id: 'longcourt', nom: 'Long ou court' + NB + '?' },
    { id: 'char', nom: 'Le char avance' }
  ],
  7: [
    { id: 'tempo', nom: 'La pulsation' },
    { id: 'figures', nom: 'Les figures' },
    { id: 'lire', nom: 'Lire et frapper' },
    { id: 'dictee', nom: 'La dictée' },
    { id: 'mesures', nom: '2, 3 ou 4 temps' + NB + '?' },
    { id: 'completer', nom: 'Compléter la mesure' },
    { id: 'deuxmains', nom: 'À deux mains' },
    { id: 'boucle', nom: 'Ma boucle' }
  ]
};

/* ───────────── les réserves de défis ───────────── */
var P = R.RESERVE = {};
// 4 ans
P.pulse = [{ bpm: 84, bete: 'ours' }, { bpm: 96, bete: 'lapin' }, { bpm: 72, bete: 'grenouille' }, { bpm: 108, bete: 'chat' }];
P.char = [{ bpm: 88, pas: 8, cache: null }, { bpm: 100, pas: 8, cache: null }, { bpm: 80, pas: 10, cache: [4, 2] }, { bpm: 96, pas: 10, cache: [4, 2] }];
P.echo = [                                   // les coups, en temps
  [[0, 1], [0, 1, 2]],
  [[0, 1, 2], [0, 1, 2, 3]],
  [[0, 0.5, 1], [0, 1, 1.5]],
  [[0, 0.5, 1, 2], [0, 1, 1.5, 2]],
  [[0, 1, 2, 2.5, 3], [0, 0.5, 1, 2, 3], [0, 0.5, 1, 1.5, 2]]
];
P.qui = [['tambour', 'maracas'], ['cloche', 'tambour'], ['clave', 'maracas', 'tambour'], ['cloche', 'clave', 'maracas'], ['tambour', 'clave', 'maracas', 'cloche']];
P.longcourt = [                              // L : un son long, C : un son court ; la première carte est la bonne
  [['L'], ['C']], [['C'], ['L']],
  [['L', 'C'], ['C', 'L']], [['C', 'L'], ['L', 'C']],
  [['C', 'C', 'L'], ['L', 'C', 'C'], ['C', 'L', 'C']], [['L', 'C', 'C'], ['C', 'C', 'L'], ['C', 'L', 'C']], [['L', 'L', 'C'], ['C', 'L', 'L'], ['L', 'C', 'L']]
];
// 7 ans
P.tempo = [{ bpm: 60, nom: 'lent' }, { bpm: 90, nom: 'modéré' }, { bpm: 120, nom: 'rapide' }, { bpm: 80, nom: 'modéré', cache: [4, 4] }, { bpm: 104, nom: 'assez vif', cache: [4, 4] }];
P.lire = [                                   // des mesures à quatre temps, de plus en plus corsées
  [['n', 'n', 'n', 'n'], ['n', 'n', 'b'], ['b', 'n', 'n'], ['n', 's', 'n', 's'], ['b', 'b'], ['n', 'n', 'n', 's']],
  [['c', 'n', 'c', 'n'], ['n', 'c', 'n', 'n'], ['c', 'c', 'n', 'n'], ['n', 'n', 'c', 'n'], ['n', 'c', 'b']],
  [['c', 'n', 's', 'n'], ['b', 'c', 'n'], ['c', 's', 'c', 'n'], ['n', 's', 'c', 'n'], ['c', 'c', 'c', 'n'], ['s', 'n', 'c', 'n']]
];
P.mesuresLire = {
  2: [['n', 'n'], ['c', 'n'], ['b'], ['n', 's'], ['c', 'c']],
  3: [['n', 'n', 'n'], ['b', 'n'], ['c', 'n', 'n'], ['n', 's', 'n'], ['n', 'b']],
  4: [['b', 'b'], ['n', 'c', 'b'], ['n', 'n', 'n', 'n'], ['c', 'c', 'n', 's'], ['b', 'n', 'n']]
};
P.completer = [                              // cartes : le nombre exact de cartes à poser (0 : comme on veut)
  [{ temps: 2, avant: ['n'], apres: [], trou: 1, cartes: 0 }, { temps: 3, avant: ['n'], apres: ['n'], trou: 1, cartes: 0 }, { temps: 2, avant: [], apres: ['c'], trou: 1, cartes: 0 }, { temps: 3, avant: ['c', 'n'], apres: [], trou: 1, cartes: 0 }],
  [{ temps: 4, avant: ['c'], apres: ['n'], trou: 2, cartes: 0 }, { temps: 4, avant: ['n', 'n'], apres: [], trou: 2, cartes: 0 }, { temps: 3, avant: [], apres: ['n'], trou: 2, cartes: 0 }],
  [{ temps: 4, avant: ['n', 'n'], apres: [], trou: 2, cartes: 1 }, { temps: 3, avant: [], apres: ['n'], trou: 2, cartes: 1 }, { temps: 4, avant: [], apres: ['b'], trou: 2, cartes: 1 }, { temps: 2, avant: [], apres: [], trou: 2, cartes: 1 }],
  [{ temps: 4, avant: ['b'], apres: [], trou: 2, cartes: 2 }, { temps: 3, avant: ['c'], apres: [], trou: 2, cartes: 2 }, { temps: 4, avant: ['n'], apres: ['n'], trou: 2, cartes: 2 }],
  [{ temps: 4, avant: ['n'], apres: [], trou: 3, cartes: 2 }, { temps: 4, avant: [], apres: ['c'], trou: 3, cartes: 2 }, { temps: 3, avant: [], apres: [], trou: 3, cartes: 2 }, { temps: 4, avant: [], apres: [], trou: 4, cartes: 2 }]
];
P.deuxmains = [                              // g : la main gauche (le tambour), d : la main droite (les claves) ; en temps, sur une mesure à 4 temps
  [{ g: [0, 2], d: [1, 3] }, { g: [0, 1], d: [2, 3] }],
  [{ g: [0, 1, 2], d: [3] }, { g: [0], d: [1, 2, 3] }, { g: [0, 3], d: [1, 2] }],
  [{ g: [0, 2], d: [1, 1.5, 3] }, { g: [0, 2], d: [1, 3, 3.5] }],
  [{ g: [0, 0.5, 2], d: [1, 3] }, { g: [0, 2, 2.5], d: [1, 3] }],
  [{ g: [0, 2, 2.5], d: [1, 1.5, 3] }, { g: [0, 0.5, 2], d: [1, 3, 3.5] }, { g: [0, 1.5, 2], d: [1, 3] }]
];
// La boucle : chaque règle regarde une ligne de la grille (8 cases : 1, et, 2, et, 3, et, 4, et).
P.boucle = [
  { regle: 'temps', rang: 'tambour', cases: [0, 2, 4, 6], texte: 'Pose le tambour sur chaque temps' + NB + ': les cases 1, 2, 3 et 4. Puis fais jouer la fanfare.', voix: 'Pose le tambour sur chaque temps : les cases un, deux, trois et quatre. Puis fais jouer la fanfare.', aide: 'Le tambour joue sur 1, 2, 3 et 4, et jamais entre deux temps.' },
  { regle: 'pairs', rang: 'clave', cases: [2, 6], texte: 'Ajoute les claves sur les temps 2 et 4 seulement.', voix: 'Ajoute les claves sur les temps deux et quatre seulement.', aide: 'Les claves jouent deux fois' + NB + ': sur le 2 et sur le 4.' },
  { regle: 'croches', rang: 'maracas', cases: [0, 1, 2, 3, 4, 5, 6, 7], texte: 'Les maracas jouent des croches' + NB + ': remplis toute leur ligne.', voix: 'Les maracas jouent des croches : remplis toute leur ligne.', aide: 'Huit croches' + NB + ': les huit cases des maracas.' },
  { regle: 'titi', rang: 'cloche', cases: [4, 5], texte: 'La cloche joue deux croches sur le temps 3, et rien d’autre.', voix: 'La cloche joue deux croches sur le temps trois, et rien d’autre.', aide: 'Deux croches sur le temps 3' + NB + ': la case 3 et la petite case juste après.' },
  { regle: 'libre', rang: '', cases: [], texte: 'À toi' + NB + '! Invente ta boucle' + NB + ': au moins 3 instruments et 8 notes.', voix: 'À toi ! Invente ta boucle, avec au moins trois instruments et huit notes. Puis fais jouer la fanfare.', aide: 'Il faut au moins 3 instruments et 8 notes.',
    solution: { tambour: [0, 3, 4], clave: [2, 6], maracas: [1, 3, 5, 7], cloche: [0] } }
];

/* ───────────── le hasard, toujours le même pour une graine ───────────── */
function hasard(graine) {
  var a = (graine >>> 0) + 0x9e3779b9;
  return function () { a |= 0; a = a + 0x6D2B79F5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; };
}
function melange(t, h) { var r = t.slice(), i, j, x; for (i = r.length - 1; i > 0; i--) { j = Math.floor(h() * (i + 1)); x = r[i]; r[i] = r[j]; r[j] = x; } return r; }
function un(t, h) { return t[Math.floor(h() * t.length)]; }
R.hasard = hasard; R.melange = melange;

/* ───────────── les défis d'un char ───────────── */
var FAB = R.FAB = {};
FAB.pulse = function () {
  return P.pulse.map(function (p, i) {
    return { t: 'pulsation', bpm: p.bpm, bete: p.bete, but: 6, tol: 0.36, cache: null,
      texte: i ? 'Tape encore avec ' + ({ lapin: 'le lapin', grenouille: 'la grenouille', chat: 'le chat' })[p.bete] + NB + '!' : 'Tape sur le tambour quand l’ours saute.',
      voix: i ? (p.bpm > 90 ? 'Plus vite ! ' : 'Plus lentement ! ') + 'Tape sur le tambour quand ' + ({ lapin: 'le lapin', grenouille: 'la grenouille', chat: 'le chat' })[p.bete] + ' saute.' : 'Écoute. L’ours danse ! Tape sur le tambour à chaque fois qu’il saute.' };
  });
};
FAB.char = function () {
  return P.char.map(function (p, i) {
    return { t: 'pulsation', bpm: p.bpm, pas: p.pas, but: p.pas, tol: 0.36, cache: p.cache, air: i,
      texte: p.cache ? 'La musique se cache un peu' + NB + ': continue à taper pareil.' : 'Tape en rythme pour faire avancer le char.',
      voix: p.cache ? 'Attention, la musique se cache un peu. Continue à taper pareil, sans t’arrêter !' : 'Tape sur le tambour en rythme, pour faire avancer le char jusqu’au drapeau.' };
  });
};
FAB.tempo = function () {
  return P.tempo.map(function (p) {
    return { t: 'pulsation', bpm: p.bpm, nom: p.nom, but: 8, tol: 0.24, cache: p.cache || null, strict: true,
      texte: p.cache ? 'Le métronome se cache par moments' + NB + ': garde la pulsation dans ta tête.' : 'Tempo ' + p.nom + NB + ': ' + p.bpm + ' battements par minute. Frappe 8 pulsations bien régulières.',
      voix: p.cache ? 'Le métronome se cache par moments. Garde la pulsation dans ta tête, et continue à frapper.' : 'Tempo ' + p.nom + '. Frappe huit pulsations bien régulières, en même temps que le métronome.' };
  });
};
FAB.fortdoux = function (h) {
  var ordre = melange(['fort', 'doux', 'fort', 'doux'], h); ordre.push(un(['fort', 'doux'], h));
  return ordre.map(function (r, i) {
    return { t: 'choix', genre: 'fortdoux', rep: r, choix: ['fort', 'doux'], instr: ['tambour', 'cloche', 'tambour', 'clave', 'tambour'][i],
      texte: 'Fort ou doux' + NB + '?', voix: i ? 'Et là : fort, ou doux ?' : 'Écoute bien. Est-ce que c’est fort, comme le gros ours ? Ou doux, comme la petite souris ?' };
  });
};
FAB.vitelent = function (h) {
  var ordre = melange(['vite', 'lent', 'vite', 'lent'], h); ordre.push(un(['vite', 'lent'], h));
  var allures = [[184, 58], [168, 63], [176, 60], [152, 69], [144, 72]];
  return ordre.map(function (r, i) {
    return { t: 'choix', genre: 'vitelent', rep: r, choix: ['vite', 'lent'], bpm: allures[i][r === 'vite' ? 0 : 1], instr: ['tambour', 'clave', 'cloche', 'tambour', 'clave'][i],
      texte: 'Vite ou lent' + NB + '?', voix: i ? 'Et là : vite, ou lent ?' : 'Écoute bien. Est-ce que ça va vite, comme le lapin ? Ou lentement, comme la tortue ?' };
  });
};
FAB.qui = function (h) {
  return P.qui.map(function (lot, i) {
    return { t: 'choix', genre: 'qui', rep: un(lot, h), choix: melange(lot, h),
      texte: 'Qui a joué derrière le rideau' + NB + '?', voix: i ? 'Et maintenant, qui a joué ?' : 'Un instrument joue derrière le rideau. Écoute, puis touche celui qui a joué.' };
  });
};
FAB.longcourt = function (h) {
  var tirage = [un(P.longcourt.slice(0, 2), h), un(P.longcourt.slice(0, 2), h), un(P.longcourt.slice(2, 4), h), un(P.longcourt.slice(2, 4), h), un(P.longcourt.slice(4), h)];
  return tirage.map(function (lot, i) {
    var cartes = melange(lot.map(function (s) { return s.join(''); }), h);
    return { t: 'choix', genre: 'longcourt', rep: lot[0].join(''), choix: cartes, sons: lot[0],
      texte: lot[0].length > 1 ? 'Dans quel ordre' + NB + '? Touche la bonne carte.' : 'Un son long ou un son court' + NB + '?',
      voix: i === 0 ? 'La trompette joue. Est-ce un son long, comme le grand serpentin ? Ou un son court, comme le petit confetti ?' : lot[0].length > 1 ? 'Écoute les sons, longs ou courts. Puis touche la carte qui montre la même chose.' : 'Et là : un son long, ou un son court ?' };
  });
};
FAB.echo = function (h) {
  return P.echo.map(function (lot, i) {
    return { t: 'echo', coups: un(lot, h), bpm: 96,
      texte: 'Écoute le perroquet, puis tape la même chose.', voix: i ? 'Écoute, puis à toi !' : 'Le perroquet tape sur son tambour. Écoute bien, puis tape la même chose sur ton tambour.' };
  });
};
FAB.figures = function (h) {
  var f = melange(R.IDS, h), noms = { n: 'une noire', c: 'deux croches', b: 'une blanche', s: 'un soupir' };
  function nom(id) { return { t: 'choix', genre: 'fig-nom', rep: id, choix: melange(R.IDS, h), figure: id, texte: 'Comment s’appelle cette figure' + NB + '?', voix: 'Comment s’appelle cette figure ?' }; }
  function temps(id) { return { t: 'choix', genre: 'fig-temps', rep: String(R.FIG[id].temps), choix: ['1', '2', '3'], figure: id, texte: 'Combien de temps ' + (id === 'c' ? 'durent ' : 'dure ') + R.FIG[id].nom + NB + '?', voix: 'Combien de temps ' + (id === 'c' ? 'durent ' : 'dure ') + R.FIG[id].nom + ' ?' }; }
  function trouver(id) { return { t: 'choix', genre: 'fig-trouver', rep: id, choix: melange(R.IDS, h), figure: id, texte: 'Touche ' + R.FIG[id].nom + '.', voix: 'Touche ' + R.FIG[id].nom + '.' }; }
  function entendre(id) { return { t: 'choix', genre: 'fig-entendre', rep: id, choix: melange(R.IDS, h), figure: id, bpm: 72, texte: 'La trompette joue une figure après les 2 tics. Laquelle' + NB + '?', voix: 'Après deux tics, la trompette joue une figure. Laquelle ? Un soupir, c’est un silence.' }; }
  function ecrire(id) { return { t: 'choix', genre: 'fig-ecrire', rep: id, choix: melange(R.IDS, h), figure: id, texte: 'Le perroquet dit «' + NB + R.FIG[id].dit.replace('-', '\u2060-\u2060') + NB + '». Quelle figure faut-il écrire' + NB + '?', voix: 'Le perroquet dit : ' + ({ n: 'ta', c: 'ti ti', b: 'taaa', s: 'chut' })[id] + '. Quelle figure faut-il écrire ?', noms: noms }; }
  return [nom(f[0]), temps(f[1]), trouver(f[2]), entendre(f[3]), ecrire(f[0]), temps(un(['b', 'c'], h)), entendre(un([f[0], f[1]], h))];
};
FAB.lire = function (h) {
  var choisies = [un(P.lire[0], h)].concat(melange(P.lire[1], h).slice(0, 2), melange(P.lire[2], h).slice(0, 2));
  return choisies.map(function (m, i) {
    return { t: 'frappe', mesure: m, temps: 4, bpm: 76, tol: 0.27,
      texte: i ? 'Lis la mesure, puis frappe-la après le décompte.' : 'Lis ce rythme. Après le décompte «' + NB + '1, 2, 3, 4' + NB + '», frappe-le sur le tambour.',
      voix: i ? 'Lis la mesure, puis frappe-la après le décompte.' : 'Lis ce rythme : ' + R.lire(m) + '. Après le décompte, un, deux, trois, quatre, frappe-le sur le tambour en suivant la baguette.' };
  });
};
FAB.deuxmains = function (h) {
  return P.deuxmains.map(function (lot, i) {
    var m = un(lot, h);
    return { t: 'frappe', mains: m, temps: 4, bpm: 72, tol: 0.27,
      texte: i ? 'Tambour à gauche, claves à droite. Après le décompte, à toi' + NB + '!' : 'Deux instruments' + NB + ': le tambour à gauche (touche F), les claves à droite (touche J). Suis la baguette.',
      voix: i ? 'Tambour à gauche, claves à droite. Après le décompte, à toi !' : 'Deux instruments pour deux mains : le tambour à gauche, les claves à droite. Après le décompte, joue chaque rond quand la baguette passe dessus.' };
  });
};
FAB.dictee = function (h) {
  var choisies = [un(P.lire[0].slice(0, 4), h)].concat(melange(P.lire[1], h).slice(0, 2), melange(P.lire[2], h).slice(0, 2));
  return choisies.map(function (m, i) {
    return { t: 'ecrire', genre: 'dictee', mesure: m, temps: 4, avant: [], apres: [], trou: 4, cartes: 0, bpm: 72,
      texte: 'Dictée' + NB + ': écoute la trompette, puis écris la mesure avec les cartes.',
      voix: i ? 'Écoute la trompette, puis écris la mesure.' : 'C’est la dictée ! Après deux tics, la trompette joue une mesure à quatre temps. Écris-la avec les cartes. Tu peux la réécouter.' };
  });
};
FAB.completer = function (h) {
  return P.completer.map(function (lot) {
    var c = un(lot, h), combien = c.cartes === 1 ? ' avec une seule carte' : c.cartes === 2 ? ' avec exactement deux cartes' : '';
    return { t: 'ecrire', genre: 'completer', mesure: null, temps: c.temps, avant: c.avant, apres: c.apres, trou: c.trou, cartes: c.cartes, bpm: 84,
      texte: 'Mesure à ' + c.temps + ' temps' + NB + ': complète-la' + combien + '.',
      voix: 'Voici une mesure à ' + c.temps + ' temps. Il manque quelque chose : complète-la' + combien + '.' };
  });
};
FAB.mesures = function (h) {
  var ordre = melange([2, 3, 4], h), lus = melange([2, 3, 4], h);
  function entendre(n, i) { return { t: 'choix', genre: 'mes-entendre', rep: String(n), choix: ['2', '3', '4'], temps: n, bpm: 108, texte: 'Le premier temps est fort. Combien de temps dans chaque mesure' + NB + '?', voix: i ? 'Et cette fois, combien de temps dans chaque mesure ?' : 'Le tambour joue fort le premier temps de chaque mesure. Compte : la mesure a deux, trois, ou quatre temps ?' }; }
  function lire(n) { return { t: 'choix', genre: 'mes-lire', rep: String(n), choix: ['2', '3', '4'], temps: n, mesure: un(P.mesuresLire[n], h), texte: 'Compte les temps de cette mesure. Quel chiffre faut-il écrire au début' + NB + '?', voix: 'Compte les temps de cette mesure. Elle a deux, trois, ou quatre temps ?' }; }
  return [entendre(ordre[0], 0), lire(lus[0]), entendre(ordre[1], 1), lire(lus[1]), entendre(ordre[2], 2), lire(lus[2])];
};
FAB.boucle = function () {
  return P.boucle.map(function (b) { return { t: 'grille', regle: b.regle, rang: b.rang, cases: b.cases, texte: b.texte, voix: b.voix, aide: b.aide, solution: b.solution || null, bpm: 100 }; });
};
R.defis = function (age, id, graine) {
  if (!FAB[id] || !R.ACT[age] || !R.ACT[age].some(function (a) { return a.id === id; })) return [];
  return FAB[id](hasard((graine || 0) * 7919 + id.length * 131 + id.charCodeAt(0)));
};

/* ───────────── ce qu'on explique après une mauvaise réponse : ce que l'enfant a choisi, et comment comparer ───────────── */
R.ECRIT = { n: 'une noire' + NB + ': un son de 1 temps', c: 'deux croches' + NB + ': deux sons rapides', b: 'une blanche' + NB + ': un son tenu 2 temps', s: 'un soupir' + NB + ': un silence' };
var DECRIT = R.DECRIT = {
  n: 'La noire a la tête pleine et une queue. Elle dure 1 temps et se dit «' + NB + 'ta' + NB + '».',
  c: 'Les deux croches ont la tête pleine et sont attachées par une barre. À deux, elles durent 1 temps' + NB + ': «' + NB + 'ti-ti' + NB + '».',
  b: 'La blanche a la tête vide et une queue. Elle dure 2 temps et se dit «' + NB + 'ta-a' + NB + '».',
  s: 'Le soupir est un silence de 1 temps' + NB + ': on ne joue rien, «' + NB + 'chut' + NB + '».'
};
var BRUIT = {
  tambour: 'Le tambour a un gros son grave' + NB + ': boum, boum.', clave: 'Les claves sont deux bâtons de bois' + NB + ': toc, toc.',
  maracas: 'Les maracas sont pleines de graines' + NB + ': tchic, tchic.', cloche: 'La cloche est en métal' + NB + ': ding, ding.'
};
var COMPARE = {
  fort: 'Fort, c’est quand l’ours tape de toutes ses forces. Là, il faut tendre l’oreille. Écoute encore.', doux: 'Doux, c’est quand la petite souris joue sans faire de bruit. Là, on entend très bien. Écoute encore.',
  vite: 'Vite, c’est quand les coups se suivent tout de suite, comme les bonds du lapin. Là, il y a de longues attentes. Écoute encore.', lent: 'Lent, c’est quand on attend longtemps entre deux coups, comme la tortue. Là, les coups se bousculent. Écoute encore.',
  L: 'Un son long dure longtemps, comme le grand serpentin. Celui-ci s’arrête tout de suite. Écoute encore.', C: 'Un son court s’arrête tout de suite, comme le petit confetti. Celui-ci dure. Écoute encore.'
};
R.expliquer = function (d, choisi) {
  if (R.EXPL && R.EXPL[d.genre]) { var e = R.EXPL[d.genre](d, choisi); if (e) return e; }
  switch (d.genre) {
    case 'fortdoux': case 'vitelent': return COMPARE[choisi];
    case 'longcourt': return choisi.length === 1 ? COMPARE[choisi] : 'Ta carte montre' + NB + ': ' + choisi.split('').map(function (x) { return x === 'L' ? 'long' : 'court'; }).join(', ') + '. Écoute encore dans quel ordre viennent les sons.';
    case 'qui': return BRUIT[choisi] + ' Ce n’est pas ce son-là. Écoute encore.';
    case 'fig-nom': case 'fig-trouver': case 'fig-ecrire': return DECRIT[choisi];
    case 'fig-entendre': return DECRIT[choisi].replace('ont la tête pleine et ', '') + ' Compare avec la trompette.';
    case 'fig-temps': return { n: 'La noire dure un seul battement du métronome.', c: 'Chaque croche dure la moitié d’un temps. Ajoute les deux moitiés.', b: 'La blanche dure aussi longtemps que deux noires à la suite.', s: 'Le soupir est un silence aussi long qu’une noire.' }[d.figure];
    case 'mes-entendre': return 'Dis «' + NB + '1' + NB + '» sur chaque coup fort, puis continue à compter jusqu’au coup fort suivant.';
    case 'mes-lire': return 'Additionne' + NB + ': la noire, le soupir et les deux croches attachées valent 1 temps, la blanche vaut 2 temps.';
  }
  return '';
};

/* ───────────── les juges ───────────── */
// Le retard régulier de l'enfant et de son appareil : le milieu de ses derniers écarts (en temps), pardonné jusqu'à 0,12 temps.
R.decalage = function (ecarts) {
  if (ecarts.length < 3) return 0;
  var t = ecarts.slice(-5).sort(function (x, y) { return x - y; });
  return Math.max(-0.12, Math.min(0.12, t[Math.floor(t.length / 2)]));
};
// La tolérance en temps, jamais plus sévère que 0,15 seconde : un écran tactile et un haut-parleur ajoutent leur propre retard.
R.tolerance = function (d) { return Math.max(d.tol, 0.15 * d.bpm / 60); };
// La pulsation : pos = l'instant de la frappe, compté en temps. Le temps le plus proche, et l'écart (négatif : en avance).
R.jugerPulsation = function (pos, tol) {
  var k = Math.round(pos), e = pos - k;
  return { k: k, ecart: e, ok: k >= 0 && Math.abs(e) <= tol };
};
// L'écho : on compare la forme du rythme, pas sa vitesse. modele en temps, frappes en secondes.
// strict : les coups doivent tomber aux bons endroits ; sinon seul leur nombre compte.
R.jugerEcho = function (modele, frappes, strict) {
  if (frappes.length !== modele.length) return { ok: false, raison: 'nombre' };
  if (!strict || modele.length < 3) return { ok: true };
  var m0 = modele[0], md = modele[modele.length - 1] - m0, f0 = frappes[0], fd = frappes[frappes.length - 1] - f0, i, pire = 0;
  if (fd <= 0) return { ok: false, raison: 'forme' };
  for (i = 1; i < modele.length - 1; i++) pire = Math.max(pire, Math.abs((modele[i] - m0) / md - (frappes[i] - f0) / fd));
  return pire <= 0.15 ? { ok: true } : { ok: false, raison: 'forme' };
};
// Une partition : attendus et frappes = [{ t (en temps), main }]. Chaque coup attendu cherche sa frappe, à tol près.
// Un retard régulier (une enceinte sans fil, un doigt prudent) est pardonné jusqu’à 0,12 temps.
R.jugerFrappes = function (attendus, frappes, tol) {
  var ecarts = [], decale = 0, pris = [], etats, bons = 0;
  attendus.forEach(function (a) {
    var mieux = null;
    frappes.forEach(function (f) { if (f.main === a.main && Math.abs(f.t - a.t) <= 0.5 && (mieux === null || Math.abs(f.t - a.t) < Math.abs(mieux))) mieux = f.t - a.t; });
    if (mieux !== null) ecarts.push(mieux);
  });
  if (ecarts.length) { ecarts.sort(function (x, y) { return x - y; }); decale = Math.max(-0.12, Math.min(0.12, ecarts[Math.floor(ecarts.length / 2)])); }
  etats = attendus.map(function (a) {
    var mieux = -1, d = 9;
    frappes.forEach(function (f, j) { var e = Math.abs(f.t - decale - a.t); if (!pris[j] && f.main === a.main && e <= tol && e < d) { d = e; mieux = j; } });
    if (mieux < 0) return false;
    pris[mieux] = true; bons++; return true;
  });
  return { ok: bons === attendus.length && frappes.length === bons, etats: etats, manques: attendus.length - bons, enTrop: frappes.length - bons, decale: decale };
};
// Les coups attendus d'un défi « frappe » (une mesure écrite, ou deux mains)
R.attendus = function (d) {
  if (d.mains) return d.mains.g.map(function (t) { return { t: t, main: 'g' }; }).concat(d.mains.d.map(function (t) { return { t: t, main: 'd' }; })).sort(function (a, b) { return a.t - b.t; });
  return R.coups(d.mesure).map(function (c) { return { t: c.t, main: 'd', i: c.i }; });
};
// La grille : { tambour: [8 cases vraies ou fausses], … }
R.grilleVide = function () { var g = {}; R.RANGS.forEach(function (r) { g[r] = [0, 0, 0, 0, 0, 0, 0, 0]; }); return g; };
R.jugerGrille = function (d, g) {
  var i, n = 0, rangs = 0;
  if (d.regle === 'libre') {
    R.RANGS.forEach(function (r) { var k = g[r].filter(Boolean).length; n += k; if (k) rangs++; });
    return { ok: rangs >= 3 && n >= 8, rang: '' };
  }
  for (i = 0; i < R.PAS; i++) if (!!g[d.rang][i] !== (d.cases.indexOf(i) >= 0)) return { ok: false, rang: d.rang };
  return { ok: true, rang: d.rang };
};
// Compléter : toutes les façons de remplir un trou (pour la vérification, et pour souffler une solution)
R.solutions = function (trou, cartes, ids) {
  var res = [];
  (function pose(reste, suite) {
    if (reste === 0) { if (!cartes || suite.length === cartes) res.push(suite); return; }
    if (cartes && suite.length >= cartes) return;
    (ids || R.IDS).forEach(function (f) { if (R.FIG[f].temps <= reste) pose(reste - R.FIG[f].temps, suite.concat(f)); });
  })(trou, []);
  return res;
};

racine.Rythmes = R;
if (typeof module !== 'undefined' && module.exports) module.exports = R;
})(typeof window !== 'undefined' ? window : globalThis);
