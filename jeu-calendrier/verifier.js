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
console.log(soucis ? soucis + ' ÉCART(S)' : 'tout est juste');
process.exit(soucis ? 1 : 0);
