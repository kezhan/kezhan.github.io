// Le solveur de l'horloge : il lit la phrase comme un enfant et refait le calcul, sans jamais regarder la réponse du jeu. Il sert à verifier.js et au robot jouer.js.
'use strict';
function nu(t) { return String(t).replace(/<[^>]+>/g, '').replace(/\u00a0/g, ' '); }
/* L'heure, relue à part. lire('huit heures et demie') → 510, sur douze heures (0 à 719). */
var MOTS = ['zéro', 'une', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze'], MIN = { cinq: 5, dix: 10, 'et quart': 15, vingt: 20, 'vingt-cinq': 25, 'et demie': 30, 'et demi': 30 };
function lire(t) {
  var m = /^(midi|minuit|(?:(\d+|[a-zé]+) heures?))(?: (moins )?(le quart|et quart|et demie?|[a-z-]+))?$/.exec(t); if (!m) return NaN;
  var h = m[2] ? (/\d/.test(m[2]) ? +m[2] : MOTS.indexOf(m[2])) : 0; if (h < 0 || h > 12 || (m[2] && !h)) return NaN;
  if ((/^une? heures/.test(t) && !/^une heure( |$)/.test(t)) || (m[4] === 'et demi' && m[2]) || (m[4] === 'et demie' && !m[2])) return NaN;   // l'accord
  var x = !m[4] ? 0 : m[4] === 'le quart' ? 15 : MIN[m[4]]; if (x == null || (m[4] === 'le quart' && !m[3])) return NaN;
  return ((h % 12) * 60 + (m[3] ? -x : x) + 720) % 720;
}
function dur(t) { t = nu(t); var m = { 'une heure': 60, 'une demi-heure': 30, 'un quart d’heure': 15, 'trois quarts d’heure': 45, 'une heure et quart': 75, 'une heure et demie': 90 }[t]; if (m) return m; m = /^(?:(\d+) heures?)?(?: ?(?:et )?(\d+)(?: minutes)?)?$/.exec(t); return m && t ? (+m[1] || 0) * 60 + (+m[2] || 0) : NaN; }
function sec(t) { var m = /^(\d+) min(?:utes)? (\d+) s(?:econdes)?$/.exec(t); return m && +m[2] < 60 ? +m[1] * 60 + +m[2] : NaN; }
function hm(t) { var m = /^(\d+) h (\d\d)$/.exec(t); return m && +m[2] < 60 ? +m[1] * 60 + +m[2] : NaN; }
var JUSTE = [      // [la phrase (titre + consigne), la réponse attendue, comment lire une réponse]
  [/Quelle heure est-il \?$/, function (x, m) { return m.t % 720; }, function (r) { var h = hm(r); return (isNaN(h) ? lire(r) : h) % 720; }],
  [/ de (\d+ h \d\d) à (\d+ h \d\d)\. Combien de temps/, function (x) { return hm(x[2]) - hm(x[1]); }, dur],
  [/pendant (.+)\. Combien de minutes/, function (x) { return dur(x[1]); }, dur],
  [/^Le film dure (.+)\. Le concert dure (\d+) minutes\./, function (x) { return dur(x[1]) > +x[2] ? 1 : dur(x[1]) < +x[2] ? 2 : 0; }, function (r) { return ['Les deux pareil', 'Le film', 'Le concert'].indexOf(r); }],
  [/en (\d+) secondes\. Combien cela fait-il/, function (x) { return +x[1]; }, sec],
  [/piste : (.+)\. Second tour : (.+)\. Combien/, function (x) { return sec(x[1]) + sec(x[2]); }, sec],
  [/à Sapinville à (\d+ h \d\d)\./, function (x, m) { var bons = m.choix.map(function (t) { return t.split(' → ').map(hm); }).filter(function (t) { return t[1] < hm(x[1]); }); return Math.max.apply(null, bons.map(function (t) { return t[0]; })); }, function (r) { return hm(r.split(' → ')[0]); }],
  [/(?:part à|commence à) (\d+ h \d\d)(?: et|\. La bûche) arrive à (\d+ h \d\d)\. Combien de temps/, function (x) { return hm(x[2]) - hm(x[1]); }, dur],
  [/Lili met (\d+) minutes, Nino met ([\d ]+) secondes et Zoé met 1 heure et (\d+) minutes\./, function (x) { var l = [+x[1] * 60, +x[2].replace(/ /g, ''), 3600 + x[3] * 60], p = Math.min.apply(null, l); return l.filter(function (v) { return v === p; }).length === 1 ? l.indexOf(p) : NaN; }, function (r) { return ['Lili', 'Nino', 'Zoé'].indexOf(r); }]
];
function mn(t) { var m = /^(\d+) h (\d\d)$/.exec(t); return m ? +m[1] * 60 + +m[2] : NaN; }
function du(t) { var m = /^(?:(\d+) heures?)?(?: ?(\d+)(?: minutes)?)?$/.exec(t); return m ? (+m[1] || 0) * 60 + (+m[2] || 0) : NaN; }
var H = '(\\d+ h \\d\\d)', DU = '(\\d+ heures?(?: \\d+)?|\\d+ minutes)', PARTS = { 'un quart': 15, 'un tiers': 20, 'une demi': 30, 'deux tiers': 40, 'trois quarts': 45, 'un douzième': 5, 'un sixième': 10 };
var REFAIRE = [
  ['prêt à ' + H + '. Il cuit ' + DU, function (x) { return mn(x[1]) - du(x[2]); }], ['commence à ' + H + ' et dure ' + DU, function (x) { return mn(x[1]) + du(x[2]); }],
  ['Il est ' + H + '. Les lutins vont faire (\\d+) .*, à (\\d+) minutes', function (x) { return mn(x[1]) + x[2] * x[3]; }], ['arriver à ' + H + '.*Il a (\\d+) minutes de retard', function (x) { return mn(x[1]) + +x[2]; }],
  ['Départ en luge à ' + H + '.*montée prend (\\d+) .*pause (\\d+) .*descente (\\d+) ', function (x) { return mn(x[1]) + +x[2] + +x[3] + +x[4]; }], ['à ' + H + ', après ' + DU, function (x) { return mn(x[1]) - du(x[2]); }],
  ['Il est ' + H + '.*dans (.+?)(?: d’heure|-heure)', function (x) { return mn(x[1]) + PARTS[x[2]]; }], ['il est ' + H + '.*on a ' + DU + ' (de retard|d’avance)', function (x) { return mn(x[1]) + (x[3] === 'de retard' ? 1 : -1) * du(x[2]); }],
  null, ['reste (\\d+) villages, à (\\d+) minutes chacun\\.', function (x) { return -x[1] * x[2]; }]
];
var PART = { 'deux cinquièmes': [2, 5], 'trois cinquièmes': [3, 5], 'cinq sixièmes': [5, 6], 'trois dixièmes': [3, 10], 'sept dixièmes': [7, 10], 'cinq douzièmes': [5, 12] }, N = '(\\d+)';
var REGLER = [
  ['sonne à ' + H + '\\. ', function (x) { return mn(x[1]); }], ['sortent jouer à ' + H + '\\. ', function (x) { return mn(x[1]); }], ['au four à ' + H + '\\. Il cuit ' + N + ' minutes', function (x) { return mn(x[1]) + +x[2]; }],
  ['Il est ' + H + '\\. Le goûter est dans ' + N + ' minutes', function (x) { return mn(x[1]) + +x[2]; }], ['Il est ' + H + '\\. Le Père Noël charge .* en ' + N + ' minutes, puis il vole ' + N + ' minutes', function (x) { return mn(x[1]) + +x[2] + +x[3]; }],
  ['train de ' + H + '\\. Il lui faut ' + N + ' minutes .*, ' + N + ' minutes .* et ' + N + ' minutes', function (x) { return mn(x[1]) - x[2] - x[3] - x[4]; }],
  ['emballe ' + N + ' cadeaux en 1 heure.*démarre à ' + H + '\\. .*emballé ' + N + ' cadeaux', function (x) { return mn(x[2]) + 60 * x[3] / x[1]; }], ['lanterne en ' + N + ' secondes\\. Il commence à ' + H + '\\. .*allumé ' + N + ' lanternes', function (x) { return mn(x[2]) + x[1] * x[3] / 60; }],
  ['commence à ' + H + '\\. Le dessert arrive (.+) d’heure plus tard', function (x) { var f = PART[x[2]]; return mn(x[1]) + 60 * f[0] / f[1]; }], ['à minuit\\. Il lui reste ' + N + ' villages, à ' + N + ' minutes chacun, et une pause de ' + N + ' minutes', function (x) { return 1440 - x[1] * x[2] - x[3]; }]
];
function q(m) { return nu(m.titre + ' ' + m.consigne); }
/** La réponse d'une question à trois choix : { v: la valeur attendue, lire: comment lire une réponse }, ou null. */
function choix(m) { var t = q(m), r = JUSTE.filter(function (j) { return j[0].test(t); }); return r.length === 1 ? { v: r[0][1](r[0][0].exec(t), m), lire: r[0][2] } : null; }
/** L'heure à mettre (en minutes depuis minuit) pour un problème des marches 3, 4 et 5, ou null. */
function regler(m) { var t = q(m), l = REGLER.concat(REFAIRE.filter(Boolean)).map(function (x) { var e = new RegExp(x[0]).exec(t); return e ? x[1](e) : null; }).filter(function (x) { return x !== null; }); return l.length === 1 ? (Math.round(l[0] * 1e6) / 1e6 + 1440) % 1440 : null; }
module.exports = { nu: nu, lire: lire, dur: dur, hm: hm, mn: mn, du: du, REFAIRE: REFAIRE, choix: choix, regler: regler };
