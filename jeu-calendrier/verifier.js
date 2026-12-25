// node verifier.js [combien] : tire des centaines d'exercices de dates (dates.js) et recalcule chaque réponse autrement,
// avec l'objet Date de JavaScript, sans reprendre les fonctions du jeu. Vérifie aussi le calendrier lui-même, jour par jour,
// le texte des aides et les fausses réponses proposées. Sort avec le code 1 au moindre écart.
'use strict';
var D = require('./dates.js');
var N = parseInt(process.argv[2], 10) || 400, soucis = 0, compte = {};
var JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
var MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
function echec(quoi, q) { soucis++; if (soucis < 30) console.log('  ECHEC ' + quoi + (q ? ' — ' + q.texte + ' → ' + JSON.stringify(q.donnees) + ' réponse ' + q.reponse : '')); }
function ok(cond, quoi, q) { if (!cond) echec(quoi, q); }
// générateur à graine, pour rejouer exactement le même tirage
function graine(g) { return function () { g |= 0; g = g + 0x6D2B79F5 | 0; var t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
var alea = graine(20261223);

/* ---- l'oracle : l'objet Date, en temps universel ---- */
function utc(a, m, j) { return new Date(Date.UTC(a, m - 1, j)); }
function jsO(a, m, j) { return (utc(a, m, j).getUTCDay() + 6) % 7; }                 // 0 = lundi
function dimO(a, m) { return new Date(Date.UTC(a, m, 0)).getUTCDate(); }
function plusO(d, n) { var x = new Date(Date.UTC(d.a, d.m - 1, d.j + n)); return { a: x.getUTCFullYear(), m: x.getUTCMonth() + 1, j: x.getUTCDate() }; }
function ecartO(d1, d2) { return Math.round((utc(d2.a, d2.m, d2.j) - utc(d1.a, d1.m, d1.j)) / 86400000); }
function bisO(a) { return new Date(Date.UTC(a, 1, 29)).getUTCMonth() === 1; }
function ecrireO(d) { return JOURS[jsO(d.a, d.m, d.j)] + ' ' + (d.j === 1 ? '1er' : d.j) + ' ' + MOIS[d.m - 1] + ' ' + d.a; }
function saisonO(m, j) { var n = m * 100 + j; return n >= 320 && n < 621 ? 0 : n >= 621 && n < 923 ? 1 : n >= 923 && n < 1221 ? 2 : 3; }
function nu(t) { return String(t).replace(/<sup>er<\/sup>/g, 'er').replace(/<sup>e<\/sup>/g, 'e').replace(/<[^>]+>/g, ''); }
function existe(t) {   // « mardi 32 mars 2025 » : la date existe-t-elle, avec ce jour de semaine ?
  var p = t.split(' '), j = parseInt(p[1], 10), m = MOIS.indexOf(p[2]) + 1, a = +p[3];
  return j >= 1 && j <= dimO(a, m) && JOURS[jsO(a, m, j)] === p[0];
}

/* ---- 1. le calendrier du jeu, jour par jour, de 1900 à 2100 ---- */
(function () {
  var a, m, j, r = D.rang(1900, 1, 1), nb = 0;
  for (a = 1900; a <= 2100; a++) {
    ok(D.bissextile(a) === bisO(a), 'bissextile ' + a);
    ok(D.joursDeLAnnee(a) === ecartO({ a: a, m: 1, j: 1 }, { a: a + 1, m: 1, j: 1 }), 'jours de l’année ' + a);
    for (m = 1; m <= 12; m++) {
      ok(D.joursDuMois(a, m) === dimO(a, m), 'jours du mois ' + m + '/' + a);
      for (j = 1; j <= dimO(a, m); j++, r++, nb++) {
        if (D.rang(a, m, j) !== r) echec('rang ' + j + '/' + m + '/' + a);
        if (D.jourSemaine(a, m, j) !== jsO(a, m, j)) echec('jour de semaine ' + j + '/' + m + '/' + a);
        var d = D.date(r); if (d.a !== a || d.m !== m || d.j !== j) echec('date inverse ' + j + '/' + m + '/' + a);
        if (a >= 2000 && a < 2040 && D.saison(m, j) !== saisonO(m, j)) echec('saison ' + j + '/' + m);
      }
    }
  }
  ok(D.rang(1970, 1, 1) === 0, 'origine');
  ok(!D.bissextile(1900) && D.bissextile(2000) && !D.bissextile(2100) && D.bissextile(2024) && !D.bissextile(2026), 'règle des siècles');
  console.log('calendrier : ' + nb + ' jours vérifiés de 1900 à 2100');
})();

/* ---- 1 bis. le début exact des saisons, recalculé ici (Meeus, « Astronomical Algorithms », ch. 27), à l'heure de Paris ---- */
(function () {
  var TERMES = [[485, 324.96, 1934.136], [203, 337.23, 32964.467], [199, 342.08, 20.186], [182, 27.85, 445267.112], [156, 73.14, 45036.886], [136, 171.52, 22518.443], [77, 222.54, 65928.934], [74, 296.72, 3034.906], [70, 243.58, 9037.513], [58, 119.81, 33718.147], [52, 297.17, 150.678], [50, 21.02, 2281.226], [45, 247.54, 29929.562], [44, 325.15, 31555.956], [29, 60.93, 4443.417], [18, 155.12, 67555.328], [17, 288.79, 4562.452], [16, 198.04, 62894.029], [14, 199.76, 31436.921], [12, 95.39, 14577.848], [12, 287.11, 31931.756], [12, 320.81, 34777.259], [9, 227.73, 1222.114], [8, 15.45, 16859.074]];
  function instant(a, k) {   // k : 0 équinoxe de mars, 1 solstice de juin, 2 équinoxe de septembre, 3 solstice de décembre
    var Y = (a - 2000) / 1000, J0 = [2451623.80984 + 365242.37404 * Y + 0.05169 * Y * Y - 0.00411 * Y * Y * Y - 0.00057 * Y * Y * Y * Y, 2451716.56767 + 365241.62603 * Y + 0.00325 * Y * Y + 0.00888 * Y * Y * Y - 0.00030 * Y * Y * Y * Y,
      2451810.21715 + 365242.01767 * Y - 0.11575 * Y * Y + 0.00337 * Y * Y * Y + 0.00078 * Y * Y * Y * Y, 2451900.05952 + 365242.74049 * Y - 0.06223 * Y * Y - 0.00823 * Y * Y * Y + 0.00032 * Y * Y * Y * Y][k];
    var T = (J0 - 2451545) / 36525, W = (35999.373 * T - 2.47) * Math.PI / 180, dl = 1 + 0.0334 * Math.cos(W) + 0.0007 * Math.cos(2 * W), S = 0;
    TERMES.forEach(function (t) { S += t[0] * Math.cos((t[1] + t[2] * T) * Math.PI / 180); });
    return new Date((J0 + 0.00001 * S / dl - 2440587.5) * 86400000 - (69 + (a - 2020) * 0.3) * 1000);   // temps terrestre → temps universel, à quelques secondes près
  }
  var paris = new Intl.DateTimeFormat('fr-FR', { timeZone: 'Europe/Paris', month: 'numeric', day: 'numeric', hour: 'numeric', minute: 'numeric', hourCycle: 'h23' }), nb = 0, limites = 0;
  ok(D.EXACT_DE === 2020 && D.EXACT_A >= 2030, 'étendue de la table des saisons');
  for (var a = D.EXACT_DE; a <= D.EXACT_A; a++) for (var k = 0; k < 4; k++) {
    var p = {}; paris.formatToParts(instant(a, k)).forEach(function (x) { p[x.type] = +x.value; });
    var d = D.debutSaison(a, k); nb++;
    ok(d.m === p.month && d.j === p.day, 'début ' + ['du printemps', 'de l’été', 'de l’automne', 'de l’hiver'][k] + ' ' + a + ' : le jeu dit le ' + d.j + '/' + d.m + ', le calcul donne le ' + p.day + '/' + p.month + ' à ' + p.hour + ' h ' + p.minute);
    if (p.hour * 60 + p.minute < 5 || p.hour * 60 + p.minute > 1435) limites++;   // à moins de 5 minutes de minuit, le calcul ne tranche pas
    ok(D.saisonLe(a, d.m, d.j) === k && D.saisonLe(a, d.m, d.j - 1) === (k + 3) % 4, 'saison la veille et le jour du changement, ' + a);
    ok(Math.abs(d.j - D.DEBUTS[k].j) <= 1, 'la date « vers le… » des questions est à plus d’un jour du vrai début en ' + a);
  }
  ok(limites === 0, limites + ' changement(s) de saison trop près de minuit pour être sûrs');
  ok(D.saisonLe(2026, 12, 23) === 3 && D.saisonLe(2027, 12, 21) === 2 && D.saisonLe(2024, 6, 20) === 1 && D.saisonLe(2026, 1, 1) === 3 && D.saisonLe(2019, 7, 1) === 1 && D.saisonLe(2075, 10, 1) === 2, 'saison d’un jour précis');
  console.log('saisons : ' + nb + ' débuts de saison recalculés de ' + D.EXACT_DE + ' à ' + D.EXACT_A + ' (heure de Paris)');
})();
/* ---- 1 ter. l'astuce des poings ---- */
(function () {
  for (var m = 1; m <= 12; m++) ok((D.BOSSES.indexOf(m) >= 0) === (dimO(2025, m) === 31), 'bosse ou creux pour le mois ' + m);
  for (var i = 0; i < 300; i++) { var m0 = 1 + i % 12, q = D.qJoursDansMois(alea, false, m0); ok(q.mois !== m0, 'le mois à éviter est reposé', q); }
})();

/* ---- 2. les exercices ---- */
function unSeulBon(q) {
  var bons = q.options.filter(function (o) { return o.ok; }), vus = {};
  ok(bons.length === 1, 'une seule bonne réponse', q);
  q.options.forEach(function (o) { ok(!vus[o.t], 'réponse en double « ' + o.t + ' »', q); vus[o.t] = 1; ok(o.t !== undefined && o.t !== 'undefined' && !/NaN|undefined/.test(o.t), 'réponse mal écrite', q); });
  return bons[0] || {};
}
function texteSain(q) {
  var t = q.texte + ' ' + q.aide(q.options ? (q.options.filter(function (o) { return !o.ok; })[0] || {}).v : -1) + ' ' + (q.options || []).map(function (o) { return (o.aide || ''); }).join(' ');
  ok(!/undefined|NaN|null|\[object/.test(t), 'texte abîmé : ' + nu(t), q);
  ok(!/ de (avril|août|octobre)| le (été|hiver|automne)/.test(nu(t)), 'élision oubliée : ' + nu(t), q);
  return nu(t);
}
var VERIFS = {
  jourDu: function (q) { var d = q.donnees, b = unSeulBon(q); ok(q.options.length === 7 && b.t === JOURS[jsO(d.a, d.m, d.j)], 'jour de la semaine', q); ok(d.j <= dimO(d.a, d.m), 'jour hors du mois', q); ok(nu(q.aide()).indexOf(JOURS[jsO(d.a, d.m, d.j)]) > 0, 'aide', q); },
  nieme: function (q) {
    var d = q.donnees, j, vus = 0, bon = 0;
    for (j = 1; j <= dimO(d.a, d.m); j++) if (jsO(d.a, d.m, j) === d.js && ++vus === d.n) bon = j;
    ok(bon > 0 && q.reponse === bon && q.juste(bon), 'n-ième jour', q);
    for (j = 1; j <= dimO(d.a, d.m); j++) ok(q.juste(j) === (j === bon), 'case ' + j + ' acceptée à tort', q);
    ok(q.montre.every(function (x) { return jsO(d.a, d.m, x) === d.js; }) && q.montre[q.montre.length - 1] === bon, 'cases montrées', q);
  },
  combien: function (q) { var d = q.donnees, j, nb = 0; for (j = 1; j <= dimO(d.a, d.m); j++) if (jsO(d.a, d.m, j) === d.js) nb++; ok(q.reponse === nb && q.juste(nb) && !q.juste(nb + 1) && !q.juste(nb - 1) && q.montre.length === nb && (nb === 4 || nb === 5), 'nombre de jours de ce nom', q); },
  plusTard: function (q) { var d = q.donnees, r = plusO(d, d.n); ok(r.m === d.m && r.a === d.a && q.reponse === r.j && q.juste(r.j) && !q.juste(d.j), 'jour du retour', q); ok(nu(q.texte).indexOf(ecrireO(d).replace(' ' + d.a, '').replace(' ' + MOIS[d.m - 1], '')) >= 0, 'jour de départ mal nommé', q); ok(nu(q.aide()).indexOf(ecrireO(r).replace(' ' + r.a, '')) >= 0, 'aide', q); },
  premierSuivant: function (q) { var d = q.donnees, s = plusO({ a: d.a, m: d.m, j: dimO(d.a, d.m) }, 1), b = unSeulBon(q); ok(s.j === 1 && b.t === JOURS[jsO(s.a, s.m, 1)] && q.texte.indexOf('1er ' + MOIS[s.m - 1]) > 0, 'premier du mois suivant', q); },
  voisin: function (q) {
    var d = q.donnees, r = plusO(d, d.n), b = unSeulBon(q);
    ok(b.t === ecrireO(r) && q.reponse === ecrireO(r), 'date voisine', q);
    ok(nu(q.texte).indexOf(ecrireO(d)) > 0, 'date du jour mal écrite', q);
    ok(q.options.length === 4, 'quatre propositions', q);
    q.options.forEach(function (o) { if (!o.ok) { ok(o.t !== ecrireO(r), 'fausse réponse juste', q); ok(!!o.aide, 'fausse réponse sans explication', q); } });
    // une fausse réponse est soit une date impossible, soit une vraie date qui n'est pas la bonne
    q.options.forEach(function (o) { if (!o.ok && existe(o.t)) { var p = o.t.split(' '); ok(ecartO(d, { a: +p[3], m: MOIS.indexOf(p[2]) + 1, j: parseInt(p[1], 10) }) !== d.n, 'fausse réponse qui tombe juste', q); } });
    ok(nu(q.aide()).indexOf(ecrireO(r)) > 0, 'aide', q);
    ok(q.niveau === 0 ? r.m === d.m : r.m !== d.m, 'niveau', q);
  },
  entre: function (q) {
    var d = q.donnees, n = ecartO(d.d1, d.d2), a = nu(q.aide());
    ok(n > 0 && q.reponse === n && q.juste(n) && !q.juste(n + 1) && !q.juste(n - 1), 'écart entre deux dates', q);
    if (d.reste !== null) { ok(d.reste === dimO(d.d1.a, d.d1.m) - d.d1.j && d.apres === d.d2.j && d.reste + d.apres === n, 'décomposition', q); ok(a.indexOf(d.reste + ' + ' + d.apres + ' = ' + n + ' jours') > 0 && a.indexOf(' a ' + dimO(d.d1.a, d.d1.m) + ' jours') > 0, 'aide', q); ok(plusO(d.d1, d.reste + 1).j === 1, 'on change bien de mois', q); }
    else ok(d.d1.m === d.d2.m && a.indexOf(d.d2.j + ' − ' + d.d1.j + ' = ' + n + ' jours') > 0, 'aide', q);
    ok(d.d2.j <= dimO(d.d2.a, d.d2.m) && d.d1.j >= 1, 'dates réelles', q);
  },
  joursDansMois: function (q) {
    var d = q.donnees, b = unSeulBon(q), n = dimO(d.a, d.m);
    if (d.avecAnnee) ok(d.m === 2 && b.t === String(n), 'février ' + d.a, q);
    else ok(b.t === (d.m === 2 ? '28 ou 29' : String(dimO(2025, d.m))), 'longueur du mois', q);
    var a = nu(q.aide());
    if (!d.avecAnnee && d.m !== 2) ok((n === 31) === (a.indexOf('bosse') > 0 && a.indexOf('31 jours') > 0) && (n === 30) === (a.indexOf('creux') > 0 && a.indexOf('30 jours') > 0), 'bosse ou creux', q);
    if (d.avecAnnee) ok(a.indexOf(n + ' jours') > 0, 'aide', q);
  },
  rangMois: function (q) { var d = q.donnees, b = unSeulBon(q), bon = d.g === 'rang' ? d.m : d.g === 'apres' ? d.m % 12 + 1 : (d.m + 10) % 12 + 1; ok(b.t === MOIS[bon - 1] && q.options.length === 4, 'rang du mois', q); ok(d.g === 'rang' || utc(2025, d.m + (d.g === 'apres' ? 1 : -1), 1).getUTCMonth() + 1 === bon, 'mois voisin', q); },
  rangJour: function (q) { var d = q.donnees, b = unSeulBon(q), n = d.g === 'apres' ? 1 : d.g === 'avant' ? -1 : 2, x = plusO({ a: 2026, m: 6, j: 1 + d.j }, n); ok(jsO(2026, 6, 1) === 0 && b.t === JOURS[jsO(x.a, x.m, x.j)] && q.options.length === 4, 'jour voisin', q); },
  duree: function (q) {
    var d = q.donnees, r = { semaine: 7, annee: 12, jour: 24, semaines: 7 * d.n, annees: 12 * d.n, saison: 3, ordinaire: 365 }[d.c];
    ok(q.reponse === r && q.juste(r) && !q.juste(r + 1), 'durée', q);
    if (d.c === 'semaines') ok(ecartO({ a: 2026, m: 3, j: 2 }, plusO({ a: 2026, m: 3, j: 2 }, 7 * d.n)) === r && q.texte.indexOf(d.n + ' semaines') > 0, 'semaines', q);
    if (d.c === 'ordinaire') ok(ecartO({ a: 2026, m: 1, j: 1 }, { a: 2027, m: 1, j: 1 }) === 365, 'année ordinaire', q);
  },
  'bissextile-laquelle': function (q) { var b = unSeulBon(q), bis = q.donnees.annees.filter(bisO); ok(bis.length === 1 && String(bis[0]) === b.t && q.reponse === bis[0], 'une seule année bissextile', q); ok(nu(q.aide(q.donnees.annees[1])).indexOf(bis[0] + ' = 4 × ' + bis[0] / 4) > 0, 'aide', q); },
  'bissextile-annee': function (q) { var a = q.donnees.a, n = ecartO({ a: a, m: 1, j: 1 }, { a: a + 1, m: 1, j: 1 }); ok(q.reponse === n && q.juste(n) && !q.juste(731 - n), 'jours dans l’année', q); var t = nu(q.aide()); ok(t.indexOf(String(n)) > 0, 'aide', q); var m = t.match(/la plus proche est (\d+)/); if (m) ok(bisO(+m[1]) && Math.abs(+m[1] - a) <= 2, 'bissextile la plus proche', q); },
  saisonDe: function (q) { var d = q.donnees, b = unSeulBon(q); ok(b.v === saisonO(d.m, d.j) && b.t === D.SAISONS[b.v], 'saison', q); ok(!(d.m % 3 === 0 && d.j >= 17 && d.j <= 25), 'trop près d’un changement de saison', q); ok(d.j <= dimO(2025, d.m), 'jour réel', q); },
  'frise-annee': function (q) { var d = q.donnees; ok(q.reponse === d.n + d.age && q.juste(d.n + d.age) && utc(d.n + d.age, 5, 5).getUTCFullYear() - utc(d.n, 5, 5).getUTCFullYear() === d.age, 'année de l’anniversaire', q); },
  'frise-age': function (q) { var d = q.donnees; ok(q.reponse === d.an - d.n && q.juste(d.an - d.n) && q.reponse >= 3 && q.reponse <= 9, 'âge', q); }
};
var TIRAGES = [
  ['qJourDu'], ['qNieme'], ['qCombien'], ['qPlusTard'], ['qPremierSuivant'], ['qVoisin', 0], ['qVoisin', 1], ['qVoisin', 2], ['qEntre', 0], ['qEntre', 1], ['qEntre', 2],
  ['qJoursDansMois'], ['qJoursDansMois', true], ['qRangMois'], ['qRangJour'], ['qDuree'], ['qBissextile', 'laquelle'], ['qBissextile', 'annee'], ['qBissextile', 'fevrier'], ['qSaisonDe'], ['qFrise', 'annee'], ['qFrise', 'age']
];
var total = 0;
TIRAGES.forEach(function (t) {
  for (var i = 0; i < N; i++) {
    var q = D[t[0]](alea, t[1]);
    total++; compte[q.genre] = (compte[q.genre] || 0) + 1;
    ok(!!VERIFS[q.genre], 'genre inconnu ' + q.genre, q);
    if (VERIFS[q.genre]) VERIFS[q.genre](q);
    texteSain(q);
    ok(typeof q.reponse !== 'undefined' && q.texte.length > 10, 'exercice incomplet', q);
  }
});
console.log('exercices : ' + total + ' tirés et recalculés (' + Object.keys(compte).map(function (k) { return k + ' ' + compte[k]; }).join(', ') + ')');

/* ---- 3. les grands calculs (grands.js) : chaque réponse est cherchée ici par un autre chemin, jour après jour avec Date ---- */
(function () {
  var G = require('./grands.js'), vus = {}, nb = 0;
  function seul(q, bon) { var b = unSeulBon(q); ok(b.t === bon, 'réponse « ' + b.t + ' » au lieu de « ' + bon + ' »', q); }
  function date3(t) { var p = t.replace('1er', '1').split(' '); return { a: +p[2], m: MOIS.indexOf(p[1]) + 1, j: +p[0] }; }
  function sans(d) { return ecrireO(d).split(' ').slice(1).join(' '); }      // « 1er mai 2027 »
  function court(d) { return sans(d).replace(/ \d+$/, ''); }
  function sommes(q) {      // toute égalité écrite dans une aide est juste
    var t = nu(q.aide(-1)), l = t.match(/\d+(?: [+−×] \d+)* = \d+(?: [+−×] \d+)*(?: [+−] \d+)?/g) || [];
    l.forEach(function (x) { var c = x.split(' = ').map(function (y) { return eval(y.replace(/−/g, '-').replace(/×/g, '*')); }); ok(c[0] === c[1], 'égalité fausse « ' + x + ' »', q); });
    return t;
  }
  function vingtNeuf(d1, d2) { var l = [], r = plusO(d1, 1); while (ecartO(r, d2) >= 0) { if (r.m === 2 && r.j === 29) l.push(r.a); r = plusO(r, 1); } return l; }      // jour après jour
  var V = {
    dansJours: function (q) { var d = q.donnees, r = plusO({ a: 2026, m: 6, j: 1 + d.j }, d.sens * d.n); ok(jsO(2026, 6, 1) === 0, 'lundi 1er juin 2026'); seul(q, JOURS[jsO(r.a, r.m, r.j)]); ok(nu(q.texte).indexOf(JOURS[d.j]) > 0 && nu(q.texte).indexOf(d.n + ' jours') > 0, 'énoncé', q); return JOURS[jsO(r.a, r.m, r.j)]; },
    moisEntre: function (q) { var d = q.donnees, n = 0, x; do { n++; x = new Date(Date.UTC(d.d1.a, d.d1.m - 1 + n, d.d1.j)); } while (x < utc(d.d2.a, d.d2.m, d.d2.j) && n < 200); ok(+x === +utc(d.d2.a, d.d2.m, d.d2.j) && q.reponse === n && q.juste(n) && !q.juste(n + 1), 'nombre de mois', q); ok(nu(q.texte).indexOf(sans(d.d1)) > 0 && nu(q.texte).indexOf(sans(d.d2)) > 0, 'énoncé', q); return n + ' mois'; },
    loin: function (q) { var d = q.donnees, n = ecartO(d.d1, d.d2); ok(d.d2.j <= dimO(d.d2.a, d.d2.m) && q.reponse === n && n > 0 && n < 1000 && q.juste(n) && !q.juste(n - 1), 'nombre de jours', q); ok(nu(q.texte).indexOf(sans(d.d1)) > 0 && nu(q.texte).indexOf(sans(d.d2)) > 0, 'énoncé', q); return n + ' jours'; },
    arrivee: function (q) { var d = q.donnees, r = plusO(d.d, d.sens * d.n); seul(q, sans(r)); q.options.forEach(function (o) { var x = date3(o.t); ok(x.j >= 1 && x.j <= dimO(x.a, x.m), 'date impossible proposée', q); }); return sans(r); },
    memeDate: function (q) { var d = q.donnees, r = JOURS[jsO(d.d.a + d.plus, d.d.m, d.d.j)]; seul(q, r); ok(nu(q.texte).indexOf('tombe un ' + JOURS[jsO(d.d.a, d.d.m, d.d.j)]) > 0, 'jour de départ', q); var l = vingtNeuf(d.d, { a: d.d.a + d.plus, m: d.d.m, j: d.d.j }), t = nu(q.aide()); ok(l.every(function (a) { return t.indexOf(String(a)) > 0; }) && (l.length > 0) === (t.indexOf('aucun 29') < 0) && t.indexOf('avance donc de ' + (d.plus + l.length) + ' jour') > 0, 'aide', q); return r; },
    regle: function (q) { var l = q.donnees.annees, b = l.filter(function (a) { return bisO(a) === q.donnees.est; }); ok(b.length === 1 && l.length === 4, 'une seule année convient', q); seul(q, String(b[0])); q.options.forEach(function (o) { if (!o.ok) ok(o.aide.indexOf(o.t + ' ') === 0 && (o.aide.split('Cherche')[0].indexOf('elle est bissextile') > 0) === bisO(o.v), 'explication d’une fausse réponse', q); }); return String(b[0]); },
    siecleFevrier: function (q) { var n = dimO(q.donnees.a, 2); seul(q, n + ' jours'); return n + ' jours'; },
    cinqFois: function (q) {
      var d = q.donnees, a, m, trouve = false, r, c, j;
      for (a = 2000; a < 2100 && !trouve; a++) for (m = 1; m <= 12 && !trouve; m++) if (dimO(a, m) === d.dim && jsO(a, m, 1) === d.j) { trouve = true; c = [0, 0, 0, 0, 0, 0, 0]; for (j = 1; j <= d.dim; j++) c[jsO(a, m, j)]++; }
      ok(trouve, 'un tel mois existe', q); r = [0, 1, 2, 3, 4, 5, 6].map(function (i) { return (d.j + i) % 7; }).filter(function (i) { return c[i] === 5; }).map(function (i) { return JOURS[i]; });
      r = r.length ? r.join(', ').replace(/, ([^,]+)$/, ' et $1') : 'aucun jour'; seul(q, r); return r;
    },
    treize: function (q) {
      var d = q.donnees, t = nu(q.texte), dates = t.match(/(\d+|1er) [a-zéû]+ \d{4}/g).map(date3), r = JOURS[jsO(dates[1].a, dates[1].m, dates[1].j)];
      ok(dates.length === 2 && t.indexOf('tombe un ' + JOURS[jsO(dates[0].a, dates[0].m, dates[0].j)]) > 0 && dates[1].j <= dimO(dates[1].a, dates[1].m), 'énoncé', q); if (d.g === 'suivant') ok(dates[0].j === 13 && dates[1].j === 13 && ecartO(dates[0], dates[1]) === dimO(d.a, d.m), 'le 13 suivant', q); seul(q, r);
      return r;
    },
    compter29: function (q) { var d = q.donnees, l = vingtNeuf(d.d1, d.d2), t = nu(q.aide()); ok(q.reponse === l.length && l.length > 1 && q.juste(l.length) && !q.juste(l.length + 1), 'nombre de 29 février', q); ok(l.every(function (a) { return t.split('.')[0].indexOf(String(a)) > 0; }) && (t.split('.')[0].match(/\d{4}/g) || []).length === l.length, 'liste des années', q); ok(d.g !== 'ne' || bisO(d.d1.a) && nu(q.texte).indexOf('29 février ' + d.d1.a) > 0, 'naissance un vrai 29 février', q); return String(l.length); },
    rythmes: function (q) { var p = q.donnees.p, n = 1; while (n % p[0] || n % p[1]) n++; if (q.type === 'nombre') { ok(q.reponse === n && q.juste(n) && !q.juste(p[0] * p[1] === n ? n + 1 : p[0] * p[1]), 'premier rendez-vous', q); return String(n); } seul(q, court(plusO(q.donnees.d, n))); q.options.forEach(function (o) { ok(o.ok === (o.v === n) && o.v > 0 && !(o.v < n && o.v % p[0] === 0 && o.v % p[1] === 0), 'un rendez-vous plus tôt', q); }); return court(plusO(q.donnees.d, n)); }
  };
  ok(G.ETAPES.length >= 8 && G.NIVEAUX.length === G.ETAPES.length && G.NIVEAUX.every(function (x, i) { return x >= 8.8 && x <= 12 && (!i || x > G.NIVEAUX[i - 1]); }), 'des étapes de plus en plus difficiles');
  G.ETAPES.forEach(function (e) {
    ok(/^[a-z]+$/.test(e.id) && !vus[e.id], 'nom d’étape'); vus[e.id] = 1; ok(e.retenir.length > 30 && e.t.length < 32, 'titre et leçon de ' + e.id);
    for (var k = 0; k < (e.n || 4); k++) for (var i = 0; i < N; i++) {
      var q = e.tirer(alea, k), f = V[q.genre]; nb++; compte[q.genre] = 1; ok(!!f, 'genre inconnu ' + q.genre, q); if (!f) continue;
      var bon = f(q), t = sommes(q); ok(t.indexOf(bon.replace(/ jours$| mois$/, '')) >= 0, 'l’aide donne la réponse « ' + bon + ' »', q); texteSain(q);
      ok(!q.options || q.options.length >= 2 && q.options.length <= 7, 'nombre de réponses', q); ok(q.type !== 'nombre' || String(q.reponse).length <= q.chiffres, 'trop de chiffres pour le pavé', q);
    }
  });
  Object.keys(V).forEach(function (g) { ok(compte[g], 'jamais tiré : ' + g); });
  console.log('grands calculs : ' + nb + ' exercices, ' + G.ETAPES.length + ' étapes');
})();

/* ---- 4. les premières images (petits.js) ---- ce que chaque image montre, écrit à part d'après dessin.js */
(function () {
  var P = require('./petits.js'), vus = {}, VU = {
    'ciel nuit': 'nuit lune étoiles noir', 'ciel midi': 'soleil jour clair', 'activite nuit': 'dort yeuxfermes', 'activite midi': 'mange', 'activite soir': 'livre',
    'saison hiver': 'neige froid bonhomme', 'saison ete': 'chaud soleil été', 'saison printemps': 'fleurs', 'saison automne': 'tombent orange', 'tenue hiver': 'bonnet', 'tenue ete': 'short', 'tenue pluie': 'bottes', 'tenue pyjama': 'pyjama',
    'gateau 1': 'une', 'gateau 2': 'deux', 'gateau 3': 'trois', 'gateau 5': 'cinq beaucoup', 'gateau 6': 'six beaucoup' };
  var CHERCHE = [[/la nuit/, 'nuit'], [/le soleil/, 'soleil'], [/la lune/, 'lune'], [/fait-il jour/, 'jour'], [/dort/, 'dort'], [/mange/, 'mange'], [/livre/, 'livre'], [/ferme les yeux/, 'yeuxfermes'], [/bonhomme/, 'bonhomme'], [/la neige/, 'neige'], [/fait-il chaud/, 'chaud'], [/fait-il froid/, 'froid'], [/l’été/, 'été'],
    [/bonnet/, 'bonnet'], [/pyjama/, 'pyjama'], [/bottes/, 'bottes'], [/short/, 'short'], [/fleurs/, 'fleurs'], [/tombent/, 'tombent'], [/orange/, 'orange'], [/avec une bougie/, 'une'], [/deux bougies/, 'deux'], [/trois bougies/, 'trois'], [/beaucoup/, 'beaucoup']];
  ok(P.ETAPES.length === P.NIVEAUX.length && P.NIVEAUX.every(function (x, i) { return x >= 3 && x < 4 && (!i || x > P.NIVEAUX[i - 1]); }), 'niveaux des premières images');
  P.ETAPES.forEach(function (e) {
    ok(/^[a-z]+$/.test(e.id) && !vus[e.id] && e.questions.length >= 4, 'étape ' + e.id); vus[e.id] = 1;
    e.questions.forEach(function (q) {
      var c = CHERCHE.filter(function (x) { return x[0].test(q.t); })[0], a = VU[q.bon.join(' ')], b = VU[q.faux.join(' ')]; ok(c && a && b, 'image ou question inconnue : ' + q.t); if (!c || !a || !b) return;
      ok(a.split(' ').indexOf(c[1]) >= 0 && b.split(' ').indexOf(c[1]) < 0, 'une image et une seule convient : ' + q.t); ok(q.t.length < 60 && q.aide.length > 15 && /[.!]$/.test(q.aide), 'phrase courte et aide : ' + q.t); ok(!/\d/.test(q.t + q.aide), 'pas de chiffre : ' + q.t);
    });
  });
  console.log('premières images : ' + P.ETAPES.length + ' étapes');
})();
console.log(soucis ? soucis + ' ÉCART(S)' : 'tout est juste');
process.exit(soucis ? 1 : 0);
