// La ronde du temps : les calculs de dates pour les plus grands (CM1 à 6e). Comme dans dates.js, tout est calculé sans l'objet Date, et verifier.js
// recalcule chaque réponse avec lui. Un exercice a la même forme que dans dates.js : { type, texte, donnees, reponse, options ou juste(v), aide(v) }.
(function (racine) {
'use strict';
var D = typeof module !== 'undefined' && module.exports ? require('./dates.js') : racine.Dates;
var J = D.JOURS, M = D.MOIS, ent = D.ent, pris = D.pris, melange = D.melange, qt = D.quantieme, ecrire = D.ecrire;

function s(n, mot) { return n + ' ' + mot + (n > 1 && !/s$/.test(mot) ? 's' : ''); }
function liste(l) { return l.length < 2 ? String(l[0] || '') : l.slice(0, -1).join(', ') + ' et ' + l[l.length - 1]; }
function jours(bon) { return J.map(function (n, i) { return { t: n, v: i, ok: i === bon }; }); }
function bien(v) { return function (x) { return x === v; }; }
function ans(d) { return ecrire(d, { annee: true }); }
// « lundi, puis encore 2 jours : mercredi »
function encore(j, r, sens) { return r ? 'Il reste ' + s(r, 'jour') + (sens < 0 ? ' à reculer' : '') + ' : c’est un <b>' + J[((j + sens * r) % 7 + 7) % 7] + '</b>.' : 'Il ne reste rien : c’est encore un <b>' + J[j] + '</b>.'; }

/* ---- quel jour serons-nous dans 100 jours ? ---- niveau 0 : 10 à 30 jours ; 1 : 31 à 100 ; 2 : en remontant le temps ; 3 : 100 à 300 */
function qDansJours(alea, niveau) {
  var j = ent(alea, 0, 6), sens = niveau === 2 ? -1 : 1, bornes = [[10, 30], [31, 99], [20, 80], [100, 300]][niveau], n;
  do { n = ent(alea, bornes[0], bornes[1]); } while (n % 7 === 0 && niveau < 3);
  var bon = ((j + sens * n) % 7 + 7) % 7, k = Math.floor(n / 7), r = n % 7;
  return { type: 'choix', genre: 'dansJours', donnees: { j: j, n: n, sens: sens }, reponse: bon, colonnes: 4,
    texte: 'Aujourd’hui, c’est ' + J[j] + '. Quel jour ' + (sens > 0 ? 'serons-nous <b>dans ' + n + ' jours</b> ?' : 'étions-nous <b>il y a ' + n + ' jours</b> ?'), options: jours(bon),
    aide: function () { return 'Tous les 7 jours, on retombe sur ' + J[j] + '. ' + n + ' = ' + k + ' × 7' + (r ? ' + ' + r : '') + '. ' + encore(j, r, sens); } };
}

/* ---- combien de mois ? ---- niveau 0 : dans la même année ; 1 : d'une année à la suivante ; 2 : plusieurs années */
function qMoisEntre(alea, niveau) {
  var a = ent(alea, 2024, 2031), ans2 = niveau === 0 ? 0 : niveau === 1 ? 1 : ent(alea, 2, 4), m1, m2, j = ent(alea, 1, 28);
  if (niveau === 0) { m1 = ent(alea, 1, 8); m2 = ent(alea, m1 + 3, 12); } else if (niveau === 1) { m1 = ent(alea, 5, 12); m2 = ent(alea, 1, m1 - 1); } else { m1 = ent(alea, 1, 12); do { m2 = ent(alea, 1, 12); } while (m2 === m1); }
  var n = 12 * ans2 + m2 - m1, d1 = { a: a, m: m1, j: j }, d2 = { a: a + ans2, m: m2, j: j }, aide;
  if (!ans2) aide = M[m1 - 1] + ' est le ' + D.nieme(m1) + ' mois, ' + M[m2 - 1] + ' le ' + D.nieme(m2) + ' : ' + m2 + ' − ' + m1 + ' = <b>' + n + ' mois</b>.';
  else {
    var pleins = m2 > m1 ? ans2 : ans2 - 1, reste = n - 12 * pleins, etape = { a: a + pleins, m: m1, j: j };
    aide = (pleins ? 'Du ' + ans(d1) + ' au ' + ans(etape) + ' : ' + s(pleins, 'an') + ', donc ' + 12 * pleins + ' mois. Puis encore ' : 'Compte les mois, l’un après l’autre, ') + (pleins ? reste + ' mois jusqu’au ' + ans(d2) + '. ' + 12 * pleins + ' + ' + reste + ' = <b>' + n + ' mois</b>.'
      : 'en passant la fin de l’année : ' + (12 - m1) + ' mois jusqu’en décembre, puis ' + m2 + '. ' + (12 - m1) + ' + ' + m2 + ' = <b>' + n + ' mois</b>.');
  }
  return { type: 'nombre', genre: 'moisEntre', donnees: { d1: d1, d2: d2 }, reponse: n, chiffres: 2, texte: 'Une fusée part le <b>' + ans(d1) + '</b> et revient le <b>' + ans(d2) + '</b>. Combien de <b>mois</b> dure le voyage ?', juste: bien(n),
    aide: function () { return aide.charAt(0).toUpperCase() + aide.slice(1); } };
}

/* ---- les jours d'un mois à un autre, sans calendrier ---- pas : le nombre de changements de mois */
function decoupe(d1, d2) {      // les morceaux : ce qui reste du premier mois, les mois entiers, les jours du dernier
  var l = [[d1.m, D.joursDuMois(d1.a, d1.m) - d1.j]], a = d1.a, m = d1.m;
  for (;;) { m++; if (m > 12) { m = 1; a++; } if (a === d2.a && m === d2.m) { l.push([m, d2.j]); return l; } l.push([m, D.joursDuMois(a, m)]); }
}
function morceaux(d1, d2) { return decoupe(d1, d2).map(function (x, i) { return M[x[0] - 1] + ' : ' + (i ? x[1] : D.joursDuMois(d1.a, d1.m) + ' − ' + d1.j + ' = ' + x[1]); }).join(' ; '); }
function qLoin(alea, pas) {
  var a = ent(alea, 2024, 2031), m = pas === 3 ? pris(alea, [1, 2, 11, 12]) : ent(alea, 1, 12), d1 = { a: a, m: m, j: ent(alea, 5, 27) }, m2 = m + pas, d2 = { a: a + (m2 > 12 ? 1 : 0), m: (m2 - 1) % 12 + 1, j: ent(alea, 2, 28) }, n = D.ecart(d1, d2);
  return { type: 'nombre', genre: 'loin', donnees: { d1: d1, d2: d2 }, reponse: n, chiffres: 3, texte: 'Nous sommes le <b>' + ans(d1) + '</b>. La fête de Timi est le <b>' + ans(d2) + '</b>. Dans combien de <b>jours</b> ?', juste: bien(n),
    aide: function () { return 'Découpe mois par mois. ' + D.MOIS[d1.m - 1].charAt(0).toUpperCase() + morceaux(d1, d2).slice(1) + '. En tout : ' + decoupe(d1, d2).map(function (x) { return x[1]; }).join(' + ') + ' = <b>' + n + ' jours</b>.'; } };
}

/* ---- la date dans tant de jours, ou il y a tant de jours ---- */
function qArrivee(alea, sens, min, max) {
  var d, n, r;
  do { d = { a: ent(alea, 2024, 2031), m: ent(alea, 1, 12), j: ent(alea, 3, 26) }; n = ent(alea, min, max); r = D.plus(d, sens * n); } while (r.m === d.m);      // on change toujours de mois
  var autres = melange(alea, [-3, -2, -1, 1, 2, 3]).slice(0, 3).map(function (x) { return D.plus(r, x); });
  var depart = sens > 0 ? d : r, fin = sens > 0 ? r : d, detail = morceaux(depart, fin);
  return { type: 'choix', genre: 'arrivee', donnees: { d: d, n: n, sens: sens }, reponse: ans(r), colonnes: 2,
    texte: sens > 0 ? 'Un bateau part le <b>' + ans(d) + '</b>. Il arrive <b>' + n + ' jours plus tard</b>. À quelle date ?' : 'Un colis est arrivé le <b>' + ans(d) + '</b>, après <b>' + n + ' jours</b> de voyage. Quel jour est-il parti ?',
    options: melange(alea, [r].concat(autres)).map(function (x) { return { t: ans(x), v: ans(x), ok: D.ecart(r, x) === 0 }; }),
    aide: function () { return 'Du ' + ecrire(depart) + ' au ' + ecrire(fin) + ', mois par mois : ' + detail + '. En tout ' + decoupe(depart, fin).map(function (x) { return x[1]; }).join(' + ') + ' = ' + n + ' jours. C’est le <b>' + ans(r) + '</b>.'; } };
}

/* ---- la même date, une ou plusieurs années plus tard ---- */
function vingtNeuf(d1, d2) {      // les années dont le 29 février tombe après d1 et jusqu'à d2
  var l = []; for (var a = d1.a; a <= d2.a; a++) if (D.bissextile(a) && D.ecart(d1, { a: a, m: 2, j: 29 }) > 0 && D.ecart({ a: a, m: 2, j: 29 }, d2) >= 0) l.push(a); return l;
}
function qMemeDate(alea, plus) {
  var d, d2, l, j, bon;
  do { d = { a: ent(alea, 2024, 2035), m: ent(alea, 1, 12), j: 0 }; d.j = ent(alea, 1, Math.min(28, D.joursDuMois(d.a, d.m))); d2 = { a: d.a + plus, m: d.m, j: d.j }; l = vingtNeuf(d, d2); } while (plus === 1 && !l.length && alea() < 0.6);
  j = D.jourSemaine(d.a, d.m, d.j); bon = D.jourSemaine(d2.a, d2.m, d2.j); var pas = plus + l.length;
  return { type: 'choix', genre: 'memeDate', donnees: { d: d, plus: plus }, reponse: bon, colonnes: 4,
    texte: 'Le ' + ans(d) + ' tombe un <b>' + J[j] + '</b>. Quel jour tombe le <b>' + ans(d2) + '</b> ?', options: jours(bon),
    aide: function () {
      return '365 = 52 × 7 + 1 : chaque année ordinaire décale d’un jour. ' + (l.length ? 'On passe aussi le 29 février ' + liste(l) + ' : un jour de plus.' : 'On ne passe aucun 29 février.') + ' On avance donc de ' + s(pas, 'jour') + ' : c’est un <b>' + J[bon] + '</b>.';
    } };
}

/* ---- la règle complète des années bissextiles ---- */
var REGLE = 'Une année est bissextile si elle se divise par 4. Mais une année qui finit par 00 ne l’est que si elle se divise par 400.';
function pourquoi(a) {
  if (a % 100 === 0) return a % 400 === 0 ? a + ' = 400 × ' + a / 400 + ' : elle est bissextile.' : a + ' finit par 00 et ne se divise pas par 400 : elle n’est pas bissextile.';
  return a % 4 === 0 ? a + ' = 4 × ' + a / 4 + ' : elle est bissextile.' : a + ' ne se divise pas par 4 : elle n’est pas bissextile.';
}
function qRegle(alea, g) {      // 'est' : trouver la bissextile ; 'pas' : trouver celle qui ne l'est pas
  var oui = [1600, 2000, 2400, 2800], non = [1700, 1800, 1900, 2100, 2200, 2300, 2500, 2600, 2700], l, bon, est = g === 'est';
  if (est) { bon = pris(alea, oui); l = melange(alea, non).slice(0, 2).concat(4 * ent(alea, 500, 520) + pris(alea, [1, 2, 3])); }
  else { bon = pris(alea, non); do { l = [pris(alea, oui), 4 * ent(alea, 501, 519), 4 * ent(alea, 480, 499)]; } while (l[1] % 100 === 0 || l[2] % 100 === 0); }
  return { type: 'choix', genre: 'regle', donnees: { est: est, annees: [bon].concat(l) }, reponse: bon, colonnes: 2, regle: REGLE,
    texte: est ? 'Laquelle de ces années est <b>bissextile</b> ?' : 'Laquelle de ces années n’est <b>pas</b> bissextile ?',
    options: melange(alea, [bon].concat(l)).map(function (a) { return { t: String(a), v: a, ok: a === bon, aide: pourquoi(a) + ' Cherche plutôt : ' + pourquoi(bon) }; }),
    aide: function () { return pourquoi(bon); } };
}
function qSiecleFevrier(alea) {      // combien de jours en février 1900 ?
  var a = pris(alea, [1600, 1700, 1800, 1900, 2000, 2100, 2200, 2300, 2400]), n = D.joursDuMois(a, 2);
  return { type: 'choix', genre: 'siecleFevrier', donnees: { a: a }, reponse: n, colonnes: 2, regle: REGLE, texte: 'Combien de jours y a-t-il en <b>février ' + a + '</b> ?',
    options: [28, 29].map(function (x) { return { t: x + ' jours', v: x, ok: x === n }; }), aide: function () { return pourquoi(a) + ' Février ' + a + ' a <b>' + n + ' jours</b>.'; } };
}

/* ---- quel jour revient cinq fois dans le mois ? ---- */
function qCinqFois(alea, dim) {
  var j = ent(alea, 0, 6), groupe = function (n) { var l = []; for (var i = 0; i < n; i++) l.push(J[(j + i) % 7]); return n ? liste(l) : 'aucun jour'; }, r = dim - 28;
  return { type: 'choix', genre: 'cinqFois', donnees: { j: j, dim: dim }, reponse: groupe(r), colonnes: 1, texte: 'Un mois de <b>' + dim + ' jours</b> commence un <b>' + J[j] + '</b>. Quels jours de la semaine y reviennent <b>cinq fois</b> ?',
    options: melange(alea, [0, 1, 2, 3]).map(function (n) { return { t: groupe(n), v: n, ok: n === r }; }),
    aide: function () { return '28 jours, c’est 4 semaines entières : chaque jour y revient quatre fois. ' + (r ? 'Il reste ' + s(r, 'jour') + ' : ' + groupe(r) + '. Cinq fois : <b>' + groupe(r) + '</b>.' : 'Il ne reste rien : <b>aucun jour</b> ne revient cinq fois.'); } };
}

/* ---- du 1er au 13, du 13 au 1er, d'un 13 au suivant ---- */
function qTreize(alea, g) {
  var a = ent(alea, 2024, 2033), m = ent(alea, 1, 12), dim = D.joursDuMois(a, m), nom = M[m - 1] + ' ' + a, n, j, bon, texte, aide;
  if (g === 'suivant') {
    var t = D.plus({ a: a, m: m, j: 13 }, dim); j = D.jourSemaine(a, m, 13); bon = D.jourSemaine(t.a, t.m, t.j); n = dim;
    texte = 'Le 13 ' + nom + ' tombe un <b>' + J[j] + '</b>. Quel jour tombe le <b>13 ' + M[t.m - 1] + ' ' + t.a + '</b> ?';
    aide = M[m - 1].charAt(0).toUpperCase() + nom.slice(1) + ' a ' + dim + ' jours : ' + dim + ' = 4 × 7' + (dim > 28 ? ' + ' + (dim - 28) : '') + '. ' + (dim > 28 ? 'On avance de ' + s(dim - 28, 'jour') + ' : c’est un' : 'C’est donc le même jour, un') + ' <b>' + J[bon] + '</b>.';
  } else {
    var avant = g === 'avant'; do { n = avant ? 13 : ent(alea, 13, dim); } while ((n - 1) % 7 === 0);
    var j1 = D.jourSemaine(a, m, 1), jn = D.jourSemaine(a, m, n), k = 1 + 7 * Math.floor((n - 1) / 7), r = n - k; j = avant ? jn : j1; bon = avant ? j1 : jn;
    texte = avant ? 'Le <b>13 ' + nom + '</b> tombe un <b>' + J[jn] + '</b>. Quel jour est le <b>1er ' + nom + '</b> ?' : 'Le 1er ' + nom + ' tombe un <b>' + J[j1] + '</b>. Quel jour tombe le <b>' + n + ' ' + nom + '</b> ?';
    aide = avant ? 'Recule par semaines : le 13 et le 6 sont des ' + J[jn] + 's. Du 6 au 1er, on recule encore de 5 jours : c’est un <b>' + J[bon] + '</b>.'
      : 'Avance par semaines : le 1er, le ' + liste([8, 15, 22, 29].filter(function (x) { return x <= k; })).replace(/, /g, ', le ').replace(' et ', ' et le ') + ' sont des ' + J[j1] + 's. Du ' + k + ' au ' + n + ', encore ' + s(r, 'jour') + ' : c’est un <b>' + J[bon] + '</b>.';
  }
  return { type: 'choix', genre: 'treize', donnees: { g: g, a: a, m: m, n: n }, reponse: bon, colonnes: 4, texte: texte, options: jours(bon), aide: function () { return aide; } };
}

/* ---- compter les 29 février ---- */
function qCompter29(alea, g) {      // 'annees' : entre deux années ; 'siecle' : en passant par une année qui finit par 00 ; 'ne' : l'anniversaire d'un 29 février
  var a, b, l, d1, d2, texte;
  if (g === 'ne') {
    a = 4 * ent(alea, 501, 510); b = a + ent(alea, 9, 30); d1 = { a: a, m: 2, j: 29 }; d2 = { a: b, m: 12, j: 31 };
    texte = 'Un petit loir est né le <b>29 février ' + a + '</b>. Combien de vrais 29 février a-t-il pu fêter <b>après sa naissance</b>, jusqu’à la fin de l’année ' + b + ' ?';
  } else {
    var c = g === 'siecle' ? pris(alea, [1900, 2000, 2100]) : 0; a = c ? c - ent(alea, 5, 15) : ent(alea, 2010, 2030); b = c ? c + ent(alea, 5, 15) : a + ent(alea, 10, 26);
    d1 = { a: a - 1, m: 12, j: 31 }; d2 = { a: b, m: 12, j: 31 };
    texte = 'Combien de fois y a-t-il un <b>29 février</b>, du 1er janvier <b>' + a + '</b> au 31 décembre <b>' + b + '</b> ?';
  }
  l = vingtNeuf(d1, d2); var n = l.length, cent = [1900, 2000, 2100].filter(function (x) { return x > d1.a && x <= b; })[0];
  return { type: 'nombre', genre: 'compter29', donnees: { g: g, d1: d1, d2: d2 }, reponse: n, chiffres: 2, regle: g === 'siecle' ? REGLE : '', texte: texte, juste: bien(n),
    aide: function () { return 'Écris les années bissextiles : ' + liste(l) + '. ' + (cent ? pourquoi(cent) + ' ' : '') + (g === 'ne' ? 'Celle de la naissance ne compte pas. ' : '') + 'Cela fait <b>' + n + '</b>.'; } };
}

/* ---- deux rythmes qui se retrouvent ---- */
var PAIRES = [[2, 3], [3, 4], [2, 5], [3, 5], [4, 6], [6, 8], [6, 9], [4, 10], [8, 12], [6, 10], [9, 12], [10, 15], [5, 7], [6, 7]];
function pgcd(a, b) { return b ? pgcd(b, a % b) : a; }
function multiples(x, n) { var l = []; for (var k = x; k <= n; k += x) l.push(k); return l.join(', '); }
function qRythmes(alea, quoi) {      // 'jours' : dans combien de jours ? ; 'date' : à quelle date ?
  var p = pris(alea, quoi === 'jours' ? PAIRES.slice(0, 7) : PAIRES.slice(4)), n = p[0] * p[1] / pgcd(p[0], p[1]);
  var debut = 'Timi arrose ses fleurs tous les <b>' + p[0] + ' jours</b> et ses arbres tous les <b>' + p[1] + ' jours</b>. ', aide = 'Les fleurs : ' + multiples(p[0], n) + '. Les arbres : ' + multiples(p[1], n) + '. Le premier nombre commun est <b>' + n + '</b>';
  if (quoi === 'jours') return { type: 'nombre', genre: 'rythmes', donnees: { p: p }, reponse: n, chiffres: 3, texte: debut + 'Aujourd’hui, il arrose tout. Dans combien de jours, au plus tôt, arrosera-t-il de nouveau <b>tout le même jour</b> ?', juste: bien(n), aide: function () { return aide + ' : dans ' + n + ' jours.'; } };
  var d = { a: ent(alea, 2024, 2031), m: ent(alea, 3, 9), j: ent(alea, 3, 28) }, r = D.plus(d, n);
  var faux = [p[0] + p[1], n + p[0], n + p[1], n - p[0], 2 * n].filter(function (x, i, l) { return x !== n && l.indexOf(x) === i && x > 0; });
  return { type: 'choix', genre: 'rythmes', donnees: { p: p, d: d }, reponse: ecrire(r), colonnes: 2, texte: debut + 'Le <b>' + ecrire(d) + '</b>, il arrose tout. Quelle est la <b>prochaine date</b> où il arrosera tout ?',
    options: melange(alea, [n].concat(melange(alea, faux).slice(0, 3))).map(function (x) { return { t: ecrire(D.plus(d, x)), v: x, ok: x === n }; }), aide: function () { return aide + '. ' + n + ' jours après le ' + ecrire(d) + ', c’est le <b>' + ecrire(r) + '</b>.'; } };
}

var G = {
  NIVEAUX: [8.8, 9.1, 9.4, 9.7, 10, 10.3, 10.7, 11, 11.3, 11.6, 12], REGLE: REGLE,
  // chaque étape a un nom (la sauvegarde s'en sert : ne pas le changer) et une question pour chaque étoile ; mois : les poings restent sous les yeux
  ETAPES: [
    { id: 'semaines', t: 'Quel jour dans cent jours ?', retenir: 'Tous les 7 jours, on retombe sur le même jour. On divise par 7 : seul le reste compte.', tirer: function (alea, k) { return qDansJours(alea, k); } },
    { id: 'voyages', t: 'Des mois et des années', retenir: 'Un an, c’est 12 mois. On compte d’abord les années entières, puis les mois qui restent.', tirer: function (alea, k) { return qMoisEntre(alea, [0, 1, 2, 2][k]); } },
    { id: 'attente', t: 'Compter sans calendrier', mois: true, retenir: 'Pour compter les jours d’une date à une autre, on découpe : la fin du premier mois, les mois entiers, puis le début du dernier.', tirer: function (alea, k) { return qLoin(alea, [1, 2, 2, 3][k]); } },
    { id: 'arrivee', t: 'Quelle date à l’arrivée ?', mois: true, retenir: 'On avance mois par mois, sans oublier que les mois n’ont pas tous la même longueur.', tirer: function (alea, k) { return k === 3 ? qArrivee(alea, -1, 20, 60) : qArrivee(alea, 1, [20, 35, 60][k], [34, 59, 100][k]); } },
    { id: 'centenaires', t: 'La vraie règle des bissextiles', retenir: 'Une année qui finit par 00 n’est bissextile que si elle se divise par 400 : 2000 l’était, 1900 et 2100 non.', tirer: function (alea, k) { return k === 1 ? qSiecleFevrier(alea) : qRegle(alea, k === 2 ? 'pas' : 'est'); } },
    { id: 'cinqfois', t: 'Quatre fois ou cinq fois ?', retenir: '28 jours font 4 semaines. Les jours en plus, au début du mois, sont ceux qui reviennent cinq fois.', tirer: function (alea, k) { return qCinqFois(alea, [30, 28, 31, 29][k]); } },
    { id: 'treize', t: 'Le mystère du vendredi 13', retenir: 'Quand le mois commence un dimanche, le 13 est un vendredi. Et de semaine en semaine, on trouve tous les autres jours.', tirer: function (alea, k) { return qTreize(alea, ['apres', 'avant', 'suivant', 'suivant'][k]); } },
    { id: 'memedate', t: 'La même date, un an après', retenir: 'D’une année à l’autre, une date avance d’un jour dans la semaine, et de deux si l’on passe un 29 février.', tirer: function (alea, k) { return qMemeDate(alea, [1, 1, 2, 5][k]); } },
    { id: 'fevriers', t: 'La chasse aux 29 février', retenir: 'Les 29 février reviennent tous les quatre ans, sauf autour de 1900 et de 2100, où il faut en attendre huit.', tirer: function (alea, k) { return qCompter29(alea, ['annees', 'ne', 'siecle', 'siecle'][k]); } },
    { id: 'rythmes', t: 'Les rendez-vous du jardin', retenir: 'Deux rythmes se retrouvent au premier nombre qui est dans les deux listes.', tirer: function (alea, k) { return qRythmes(alea, k < 2 ? 'jours' : 'date'); } },
    { id: 'maitre', t: 'Le grand maître du temps', retenir: 'Diviser par 7, découper par mois, guetter les 29 février : tu sais voyager dans tout le calendrier !', n: 5,
      tirer: function (alea, k) { return [function () { return qArrivee(alea, -1, 70, 150); }, function () { return qMemeDate(alea, 5); }, function () { return qLoin(alea, 3); }, function () { return qCompter29(alea, 'siecle'); }, function () { return qDansJours(alea, 3); }][k](); } }
  ],
  qDansJours: qDansJours, qMoisEntre: qMoisEntre, qLoin: qLoin, qArrivee: qArrivee, qMemeDate: qMemeDate, qRegle: qRegle, qSiecleFevrier: qSiecleFevrier, qCinqFois: qCinqFois, qTreize: qTreize, qCompter29: qCompter29, qRythmes: qRythmes, PAIRES: PAIRES
};
if (typeof module !== 'undefined' && module.exports) module.exports = G; else racine.Grands = G;
})(typeof window !== 'undefined' ? window : this);
