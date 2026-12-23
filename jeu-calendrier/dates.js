// La ronde du temps : le calendrier et les exercices de dates.
// Tout est calculé ici, sans l'objet Date du navigateur (verifier.js recalcule chaque réponse avec Date, lui).
// Un exercice : { type, texte, donnees (ce qui a été tiré), reponse, options ou juste(v), aide(v) }.
(function (racine) {
'use strict';

var JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
var MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
var SAISONS = ['printemps', 'été', 'automne', 'hiver'];
// début des saisons en France (hémisphère Nord), à un jour près selon les années
var DEBUTS = [{ m: 3, j: 20 }, { m: 6, j: 21 }, { m: 9, j: 23 }, { m: 12, j: 21 }];

function bissextile(a) { return (a % 4 === 0 && a % 100 !== 0) || a % 400 === 0; }
function joursDuMois(a, m) { return [31, bissextile(a) ? 29 : 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31][m - 1]; }
function joursDeLAnnee(a) { return bissextile(a) ? 366 : 365; }
// numéro du jour compté depuis le 1er janvier 1970 (calendrier grégorien)
function rang(a, m, j) {
  if (m <= 2) a -= 1;
  var ere = Math.floor(a / 400), ade = a - ere * 400;
  var jda = Math.floor((153 * (m > 2 ? m - 3 : m + 9) + 2) / 5) + j - 1;
  return ere * 146097 + ade * 365 + Math.floor(ade / 4) - Math.floor(ade / 100) + jda - 719468;
}
function date(r) {
  r += 719468;
  var ere = Math.floor(r / 146097), jde = r - ere * 146097;
  var ade = Math.floor((jde - Math.floor(jde / 1460) + Math.floor(jde / 36524) - Math.floor(jde / 146096)) / 365);
  var jda = jde - (365 * ade + Math.floor(ade / 4) - Math.floor(ade / 100));
  var mp = Math.floor((5 * jda + 2) / 153), j = jda - Math.floor((153 * mp + 2) / 5) + 1, m = mp < 10 ? mp + 3 : mp - 9;
  return { a: ade + ere * 400 + (m <= 2 ? 1 : 0), m: m, j: j };
}
function rangDe(d) { return rang(d.a, d.m, d.j); }
function jourSemaine(a, m, j) { return ((rang(a, m, j) + 3) % 7 + 7) % 7; }   // 0 = lundi ; le 1er janvier 1970 était un jeudi
function plus(d, n) { return date(rangDe(d) + n); }
function ecart(d1, d2) { return rangDe(d2) - rangDe(d1); }
function saison(m, j) {   // 0 printemps, 1 été, 2 automne, 3 hiver
  var s = 3;
  for (var i = 0; i < 4; i++) if (m > DEBUTS[i].m || (m === DEBUTS[i].m && j >= DEBUTS[i].j)) s = i;
  return s;
}
// Le jour exact où chaque saison commence, à l'heure de Paris, de 2020 à 2037 (équinoxes et solstices calculés ; verifier.js les recalcule).
// Une lettre par année : pour le printemps a = 19 mars, b = 20 mars ; l'été a = 20 juin, b = 21 juin ;
// l'automne a = 22 septembre, b = 23 septembre ; l'hiver a = 21 décembre, b = 22 décembre.
var AN0 = 2020, EXACT = ['bbbbbbbbbbbbbbbbbb', 'abbbabbbabbbabbbab', 'aabbaabbaabbaabbaa', 'aaabaaabaaabaaabaa'];
var PREMIER = [19, 20, 22, 21];
// (en 2038 l'automne commence à minuit et deux minutes : trop juste pour l'affirmer, la table s'arrête avant)
// le jour du mois où commence la saison s (0 printemps … 3 hiver) de l'année a ; hors de la table, la date habituelle
function debutSaison(a, s) {
  var c = a >= AN0 && a < AN0 + EXACT[s].length ? EXACT[s].charAt(a - AN0) : '';
  return { m: DEBUTS[s].m, j: c ? PREMIER[s] + (c === 'b' ? 1 : 0) : DEBUTS[s].j };
}
// la saison d'un jour précis, année comprise (pour l'accueil : « aujourd'hui, c'est l'hiver »)
function saisonLe(a, m, j) {
  var s = 3;
  for (var i = 0; i < 4; i++) { var d = debutSaison(a, i); if (m > d.m || (m === d.m && j >= d.j)) s = i; }
  return s;
}
function nieme(n) { return n === 1 ? '1<sup>er</sup>' : n + '<sup>e</sup>'; }
function quantieme(j) { return j === 1 ? '1er' : String(j); }
// « mardi 1er février 2028 »
function ecrire(d, o) {
  o = o || {};
  return (o.jour ? JOURS[jourSemaine(d.a, d.m, d.j)] + ' ' : '') + quantieme(d.j) + ' ' + MOIS[d.m - 1] + (o.annee ? ' ' + d.a : '');
}
function de(nom) { return (/^[aeiouéèhAEIOU]/.test(nom) ? 'd’' : 'de ') + nom; }
function pluriel(nom) { return nom + 's'; }

/* ---- tirages ---- */
function ent(alea, a, b) { return a + Math.floor(alea() * (b - a + 1)); }
function pris(alea, t) { return t[Math.floor(alea() * t.length)]; }
function melange(alea, t) {
  var r = t.slice();
  for (var i = r.length - 1; i > 0; i--) { var k = Math.floor(alea() * (i + 1)), x = r[i]; r[i] = r[k]; r[k] = x; }
  return r;
}
function moisAuHasard(alea) { return { a: ent(alea, 2024, 2031), m: ent(alea, 1, 12) }; }
function optionsJours(bon) { return JOURS.map(function (n, i) { return { t: n, v: i, ok: i === bon }; }); }

/* ---- lire un calendrier ---- */
// Quel jour de la semaine tombe le 14 ?
function qJourDu(alea) {
  var c = moisAuHasard(alea), j = ent(alea, 1, joursDuMois(c.a, c.m)), js = jourSemaine(c.a, c.m, j);
  return {
    type: 'choix', genre: 'jourDu', donnees: { a: c.a, m: c.m, j: j }, reponse: js, cal: { a: c.a, m: c.m }, montre: [j], colonnes: 4,
    texte: 'Voici le calendrier ' + de(MOIS[c.m - 1]) + ' ' + c.a + '. Quel jour de la semaine tombe le <b>' + quantieme(j) + '</b> ?',
    options: optionsJours(js),
    aide: function () { return 'Cherche la case ' + quantieme(j) + ', puis remonte tout en haut de sa colonne : le ' + quantieme(j) + ' ' + MOIS[c.m - 1] + ' ' + c.a + ' est un <b>' + JOURS[js] + '</b>.'; }
  };
}
// Touche le 2e mercredi du mois.
function qNieme(alea) {
  var c = moisAuHasard(alea), n = ent(alea, 1, 4), js = ent(alea, 0, 6);
  var premier = (js - jourSemaine(c.a, c.m, 1) + 7) % 7 + 1, j = premier + 7 * (n - 1), liste = [];
  for (var k = 0; k < n; k++) liste.push(premier + 7 * k);
  return {
    type: 'grille', genre: 'nieme', donnees: { a: c.a, m: c.m, n: n, js: js }, reponse: j, cal: { a: c.a, m: c.m }, montre: liste,
    texte: 'Sur le calendrier ' + de(MOIS[c.m - 1]) + ' ' + c.a + ', touche le <b>' + nieme(n) + ' ' + JOURS[js] + '</b> du mois.',
    juste: function (v) { return v === j; },
    aide: function () {
      return 'Descends dans la colonne « ' + JOURS[js] + ' » en comptant les cases : ' + liste.map(quantieme).join(', ') + '. Le ' + nieme(n) + ' ' + JOURS[js] + ' est le <b>' + quantieme(j) + '</b>.';
    }
  };
}
// Combien de samedis ce mois-ci ?
function qCombien(alea) {
  var c = moisAuHasard(alea), js = ent(alea, 0, 6), liste = [];
  for (var j = (js - jourSemaine(c.a, c.m, 1) + 7) % 7 + 1; j <= joursDuMois(c.a, c.m); j += 7) liste.push(j);
  return {
    type: 'nombre', genre: 'combien', donnees: { a: c.a, m: c.m, js: js }, reponse: liste.length, cal: { a: c.a, m: c.m }, montre: liste, chiffres: 1,
    texte: 'Combien y a-t-il de <b>' + pluriel(JOURS[js]) + '</b> en ' + MOIS[c.m - 1] + ' ' + c.a + ' ?',
    juste: function (v) { return v === liste.length; },
    aide: function () { return 'Compte les cases de la colonne « ' + JOURS[js] + ' » : ' + liste.map(quantieme).join(', ') + '. Il y a <b>' + liste.length + ' ' + pluriel(JOURS[js]) + '</b>.'; }
  };
}
// Timi part le mercredi 12 ; il revient 10 jours plus tard : touche le jour de son retour.
function qPlusTard(alea) {
  var c = moisAuHasard(alea), dim = joursDuMois(c.a, c.m), sem = alea() < 0.4 ? ent(alea, 1, 2) : 0;
  var n = sem ? 7 * sem : pris(alea, [3, 4, 5, 6, 8, 9, 10, 11, 12]), j = ent(alea, 1, dim - n), r = j + n;
  var duree = sem === 1 ? 'une semaine' : sem === 2 ? 'deux semaines' : n + ' jours';
  return {
    type: 'grille', genre: 'plusTard', donnees: { a: c.a, m: c.m, j: j, n: n }, reponse: r, cal: { a: c.a, m: c.m }, depart: [j], montre: [r],
    texte: 'Timi part en voyage le <b>' + ecrire({ a: c.a, m: c.m, j: j }, { jour: true }) + '</b>. Il revient <b>' + duree + ' plus tard</b>. Touche le jour de son retour.',
    juste: function (v) { return v === r; },
    aide: function () {
      return (sem ? 'Une semaine plus tard, on retrouve le même jour de la semaine, une ligne plus bas' + (sem === 2 ? ' ; deux semaines, deux lignes plus bas' : '') + '. ' : 'Avance de ' + n + ' cases à partir du ' + quantieme(j) + ' : ') +
        quantieme(j) + ' + ' + n + ' = ' + r + '. Timi revient le <b>' + ecrire({ a: c.a, m: c.m, j: r }, { jour: true }) + '</b>.';
    }
  };
}
// Le calendrier de mars est affiché : quel jour de la semaine sera le 1er avril ?
function qPremierSuivant(alea) {
  var c = moisAuHasard(alea), dim = joursDuMois(c.a, c.m), s = plus({ a: c.a, m: c.m, j: dim }, 1), js = jourSemaine(s.a, s.m, 1);
  return {
    type: 'choix', genre: 'premierSuivant', donnees: { a: c.a, m: c.m }, reponse: js, cal: { a: c.a, m: c.m }, montre: [dim], colonnes: 4,
    texte: 'Voici ' + MOIS[c.m - 1] + ' ' + c.a + '. Le mois suivant n’est pas affiché : quel jour de la semaine sera le <b>1er ' + MOIS[s.m - 1] + '</b> ?',
    options: optionsJours(js),
    aide: function () {
      return 'Le dernier jour ' + de(MOIS[c.m - 1]) + ' est le ' + JOURS[jourSemaine(c.a, c.m, dim)] + ' ' + dim + '. Le lendemain, c’est le <b>' + JOURS[js] + '</b> 1er ' + MOIS[s.m - 1] + (s.a !== c.a ? ' ' + s.a : '') + '.';
    }
  };
}

/* ---- la date d'hier et de demain ---- */
var VOISINS = { '-2': ['Quelle était la date d’<b>avant-hier</b> ?', 'Avant-hier, c’est deux jours plus tôt'], '-1': ['Quelle était la date d’<b>hier</b> ?', 'Hier, c’est un jour plus tôt'],
  '1': ['Quelle sera la date de <b>demain</b> ?', 'Demain, c’est un jour plus tard'], '2': ['Quelle sera la date d’<b>après-demain</b> ?', 'Après-demain, c’est deux jours plus tard'] };
// niveau 0 : au milieu d'un mois ; 1 : on change de mois (ou d'année) ; 2 : avant-hier et après-demain aussi
function qVoisin(alea, niveau) {
  var c = moisAuHasard(alea), dim = joursDuMois(c.a, c.m), n = niveau === 2 ? pris(alea, [-2, -1, 1, 2]) : pris(alea, [-1, 1]), j;
  if (niveau === 0) j = ent(alea, 4, dim - 4);
  else if (alea() < 0.25) { c.m = n > 0 ? 2 : 3; dim = joursDuMois(c.a, c.m); j = n > 0 ? dim : 1; }   // la fin de février
  else if (alea() < 0.2) { c.m = n > 0 ? 12 : 1; dim = 31; j = n > 0 ? 31 : 1; }                        // le réveillon
  else j = n > 0 ? dim - ent(alea, 0, n - 1) : 1 + ent(alea, 0, -n - 1);
  var b = { a: c.a, m: c.m, j: j }, r = plus(b, n), change = r.m !== b.m, tout = { jour: true, annee: true };
  var faux = function (jj, mm, aa, js) { return JOURS[js] + ' ' + quantieme(jj) + ' ' + MOIS[mm - 1] + ' ' + aa; };
  var jsr = jourSemaine(r.a, r.m, r.j), jsb = jourSemaine(b.a, b.m, b.j), naif = Math.max(0, b.j + n), autre = plus(b, 2 * n);
  var options = [
    { t: ecrire(r, tout), ok: true },
    { t: faux(r.j, r.m, r.a, jsb), aide: 'Le jour de la semaine change aussi : ' + (n > 0 ? 'après ' : 'avant ') + JOURS[jsb] + (Math.abs(n) === 2 ? ', on compte deux jours' : '') + ', c’est ' + JOURS[jsr] + '.' },
    change ? { t: faux(naif, b.m, b.a, jsr), aide: naif < 1 ? 'Le ' + naif + ' ' + MOIS[b.m - 1] + ' n’existe pas : avant le 1er ' + MOIS[b.m - 1] + ', on retourne à la fin ' + de(MOIS[r.m - 1]) + '.'
      : 'Le ' + naif + ' ' + MOIS[b.m - 1] + ' n’existe pas : ' + MOIS[b.m - 1] + (b.m === 2 ? ' ' + b.a : '') + ' n’a que ' + dim + ' jours.' }
      : { t: ecrire(plus(b, -n), tout), aide: n > 0 ? 'Ça, c’était avant aujourd’hui. On cherche un jour qui vient après.' : 'Ça, ce sera après aujourd’hui. On cherche un jour qui est déjà passé.' },
    change ? { t: faux(r.j, b.m, b.a, jsr), aide: 'Attention, on change de mois : le ' + quantieme(r.j) + ' ' + MOIS[b.m - 1] + ' est déjà passé' + (n > 0 ? '' : ' ou pas encore arrivé') + '.' }
      : { t: ecrire(autre, tout), aide: 'Compte bien : ' + VOISINS[n][1].toLowerCase() + ', pas plus.' }
  ];
  if (change && n < 0) options[3].aide = 'Attention, on change de mois : avant le 1er ' + MOIS[b.m - 1] + ', on est encore en ' + MOIS[r.m - 1] + '.';
  var fin = (n > 0 ? 'après' : 'avant') + ' le ' + ecrire(b) + (change ? (n > 0 ? ' (' + MOIS[b.m - 1] + (b.m === 2 ? ' ' + b.a : '') + ' a ' + dim + ' jours)' : '') + ', on change de mois' : '');
  return {
    type: 'choix', genre: 'voisin', donnees: { a: b.a, m: b.m, j: b.j, n: n }, reponse: ecrire(r, tout), colonnes: 1, niveau: niveau,
    frise3: { n: n, b: ecrire(b, tout), r: ecrire(r, tout) },
    texte: 'Aujourd’hui, nous sommes le <b>' + ecrire(b, tout) + '</b>. ' + VOISINS[n][0],
    options: melange(alea, options),
    aide: function () { return VOISINS[n][1] + ' : ' + fin + '. C’est le <b>' + ecrire(r, tout) + '</b>.'; }
  };
}

/* ---- combien de jours entre deux dates ---- */
var ATTENTES = ['L’anniversaire de Timi est le', 'Les vacances commencent le', 'La fête de l’école est le', 'Le spectacle a lieu le', 'La sortie en forêt est le'];
// niveau 0 : dans le même mois ; 1 : à cheval sur deux mois ; 2 : en passant par la fin de février ou de l'année
function qEntre(alea, niveau) {
  var a = ent(alea, 2024, 2031), m, j1, d1, d2, dim, apres;
  if (niveau === 0) { m = ent(alea, 1, 12); dim = joursDuMois(a, m); j1 = ent(alea, 1, dim - 4); d1 = { a: a, m: m, j: j1 }; d2 = { a: a, m: m, j: ent(alea, j1 + 3, Math.min(dim, j1 + 16)) }; }
  else {
    m = niveau === 2 ? pris(alea, [2, 2, 12]) : pris(alea, [1, 3, 4, 5, 6, 7, 8, 9, 10, 11]);
    dim = joursDuMois(a, m); j1 = dim - ent(alea, 1, 9); apres = ent(alea, 1, 12);
    d1 = { a: a, m: m, j: j1 }; d2 = plus({ a: a, m: m, j: dim }, apres);
  }
  var n = ecart(d1, d2), an = niveau === 2, o = { annee: an }, quoi = pris(alea, ATTENTES);
  return {
    type: 'nombre', genre: 'entre', donnees: { d1: d1, d2: d2, reste: niveau ? dim - j1 : null, apres: niveau ? apres : null }, reponse: n, chiffres: 2, niveau: niveau,
    cal: { a: d1.a, m: d1.m }, cal2: d2.m !== d1.m ? { a: d2.a, m: d2.m } : null, depart: [d1.j], arrivee: [d2.j],
    texte: 'Nous sommes le <b>' + ecrire(d1, o) + '</b>. ' + quoi + ' <b>' + ecrire(d2, o) + '</b>. Dans combien de jours ?',
    juste: function (v) { return v === n; },
    aide: function () {
      if (!niveau) return 'Du ' + quantieme(d1.j) + ' au ' + ecrire(d2) + ' : ' + d2.j + ' − ' + d1.j + ' = <b>' + n + ' jours</b>. Tu peux aussi compter les cases, sans compter celle de départ.';
      return MOIS[m - 1].charAt(0).toUpperCase() + MOIS[m - 1].slice(1) + (m === 2 ? ' ' + a : '') + ' a ' + dim + ' jours : du ' + quantieme(j1) + ' à la fin du mois, il reste ' + dim + ' − ' + j1 + ' = ' + (dim - j1) + (dim - j1 > 1 ? ' jours' : ' jour') +
        '. Puis ' + apres + (apres > 1 ? ' jours' : ' jour') + ' en ' + MOIS[d2.m - 1] + '. ' + (dim - j1) + ' + ' + apres + ' = <b>' + n + ' jours</b>.';
    }
  };
}

/* ---- les mois, leur rang, leur longueur ---- */
var BOSSES = [1, 3, 5, 7, 8, 10, 12];   // les mois de 31 jours : sur les bosses des poings
// sauf : un mois à ne pas reposer (celui de la question d'avant)
function qJoursDansMois(alea, avecAnnee, sauf) {
  var m = avecAnnee ? 2 : ent(alea, 1, 12);
  while (!avecAnnee && m === sauf) m = ent(alea, 1, 12);
  var a = ent(alea, 2024, 2040), n = joursDuMois(a, m), nom = MOIS[m - 1];
  var bon = avecAnnee ? String(n) : m === 2 ? '28 ou 29' : String(n);
  var opts = (avecAnnee ? ['28', '29', '30'] : ['28 ou 29', '30', '31']).map(function (t) { return { t: t, ok: t === bon }; });
  return {
    type: 'choix', genre: 'joursDansMois', donnees: { a: a, m: m, avecAnnee: !!avecAnnee }, reponse: bon, mois: m, colonnes: 3,
    texte: 'Combien de jours y a-t-il en <b>' + nom + (avecAnnee ? ' ' + a : '') + '</b> ?',
    options: opts,
    aide: function () {
      if (avecAnnee) return bissextile(a) ? a + ' est une année bissextile (' + a + ' = 4 × ' + (a / 4) + ') : février a <b>29 jours</b>.' : a + ' n’est pas une année bissextile : février a <b>28 jours</b>.';
      if (m === 2) return 'Février est le mois le plus court, dans un creux : <b>28 jours</b>, et 29 les années bissextiles.';
      return BOSSES.indexOf(m) >= 0 ? 'Compte les mois sur tes poings : ' + nom + ' tombe sur une bosse. Bosse = <b>31 jours</b>.' : 'Compte les mois sur tes poings : ' + nom + ' tombe dans un creux. Creux = <b>30 jours</b> (sauf février).';
    }
  };
}
function qRangMois(alea) {
  var g = pris(alea, ['rang', 'apres', 'avant']), m = ent(alea, 1, 12), bon, texte, aide;
  if (g === 'rang') { bon = m; texte = 'Quel est le <b>' + nieme(m) + '</b> mois de l’année ?'; aide = 'Récite les mois en comptant sur tes doigts : ' + MOIS.slice(0, m).join(', ') + '. Le ' + nieme(m) + ' mois est <b>' + MOIS[m - 1] + '</b>.'; }
  else if (g === 'apres') { bon = m % 12 + 1; texte = 'Quel mois vient juste <b>après</b> ' + MOIS[m - 1] + ' ?'; aide = 'Après ' + MOIS[m - 1] + ' vient <b>' + MOIS[bon - 1] + '</b>' + (m === 12 ? ' : une nouvelle année commence.' : '.'); }
  else { bon = (m + 10) % 12 + 1; texte = 'Quel mois vient juste <b>avant</b> ' + MOIS[m - 1] + ' ?'; aide = 'Juste avant ' + MOIS[m - 1] + ', il y a <b>' + MOIS[bon - 1] + '</b>' + (m === 1 ? ' : le dernier mois de l’année d’avant.' : '.'); }
  var faux = melange(alea, [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12].filter(function (x) { return x !== bon && x !== m; })).slice(0, 2);
  if (g !== 'rang') faux.push(g === 'apres' ? (m + 10) % 12 + 1 : m % 12 + 1); else faux.push(melange(alea, [bon % 12 + 1, (bon + 10) % 12 + 1].filter(function (x) { return faux.indexOf(x) < 0; }))[0] || (bon + 5) % 12 + 1);
  var vus = {}, liste = [bon].concat(faux).filter(function (x) { if (vus[x]) return false; vus[x] = 1; return true; });
  for (var k = 1; liste.length < 4; k++) if (!vus[k] && k !== m) { vus[k] = 1; liste.push(k); }
  return {
    type: 'choix', genre: 'rangMois', donnees: { g: g, m: m }, reponse: bon, colonnes: 2,
    texte: texte, options: melange(alea, liste).map(function (x) { return { t: MOIS[x - 1], v: x, ok: x === bon }; }),
    aide: function () { return aide; }
  };
}
function qRangJour(alea) {
  var g = pris(alea, ['apres', 'avant', 'surlendemain']), j = ent(alea, 0, 6), bon = (j + (g === 'apres' ? 1 : g === 'avant' ? 6 : 2)) % 7;
  var texte = g === 'apres' ? 'Quel jour vient juste <b>après</b> ' + JOURS[j] + ' ?' : g === 'avant' ? 'Quel jour vient juste <b>avant</b> ' + JOURS[j] + ' ?' : 'Aujourd’hui, c’est ' + JOURS[j] + '. Quel jour serons-nous <b>après-demain</b> ?';
  var aide = g === 'apres' ? 'Après ' + JOURS[j] + ' vient <b>' + JOURS[bon] + '</b>' + (j === 6 ? ' : une nouvelle semaine commence.' : '.')
    : g === 'avant' ? 'Juste avant ' + JOURS[j] + ', il y a <b>' + JOURS[bon] + '</b>.' : 'Demain, ' + JOURS[(j + 1) % 7] + ' ; après-demain, <b>' + JOURS[bon] + '</b>.';
  var liste = [bon].concat(melange(alea, [0, 1, 2, 3, 4, 5, 6].filter(function (x) { return x !== bon && x !== j; })).slice(0, 3));
  return { type: 'choix', genre: 'rangJour', donnees: { g: g, j: j }, reponse: bon, colonnes: 2, texte: texte,
    options: melange(alea, liste).map(function (x) { return { t: JOURS[x], v: x, ok: x === bon }; }), aide: function () { return aide; } };
}

/* ---- les durées et les années bissextiles ---- */
function qDuree(alea, deja) {
  var n = ent(alea, 2, 4), n2 = ent(alea, 2, 3);
  var banque = [
    { c: 'semaine', t: 'Combien de jours y a-t-il dans <b>une semaine</b> ?', r: 7, a: 'Du lundi au dimanche, une semaine compte <b>7 jours</b>.' },
    { c: 'annee', t: 'Combien de mois y a-t-il dans <b>une année</b> ?', r: 12, a: 'De janvier à décembre, une année compte <b>12 mois</b>.' },
    { c: 'jour', t: 'Combien d’heures y a-t-il dans <b>une journée entière</b>, le jour et la nuit ?', r: 24, a: 'Une journée entière dure <b>24 heures</b> : la petite aiguille fait deux tours du cadran.' },
    { c: 'semaines', t: 'Combien de jours y a-t-il dans <b>' + n + ' semaines</b> ?', r: 7 * n, a: 'Une semaine, c’est 7 jours : ' + n + ' × 7 = <b>' + 7 * n + ' jours</b>.', d: { n: n } },
    { c: 'annees', t: 'Combien de mois y a-t-il dans <b>' + n2 + ' années</b> ?', r: 12 * n2, a: 'Une année, c’est 12 mois : ' + n2 + ' × 12 = <b>' + 12 * n2 + ' mois</b>.', d: { n: n2 } },
    { c: 'saison', t: 'Une année a 4 saisons de même longueur, ou presque. Combien de <b>mois</b> dure à peu près une saison ?', r: 3, a: '12 mois partagés en 4 saisons : chaque saison dure environ <b>3 mois</b>.' },
    { c: 'ordinaire', t: 'Combien de jours compte <b>une année ordinaire</b>, qui n’est pas bissextile ?', r: 365, a: 'Une année ordinaire compte <b>365 jours</b>. Une année bissextile en a un de plus : 366.' }
  ].filter(function (q) { return !deja || deja.indexOf(q.c) < 0; });
  var q = pris(alea, banque);
  return { type: 'nombre', genre: 'duree', donnees: { c: q.c, n: q.d ? q.d.n : null }, reponse: q.r, chiffres: 3, texte: q.t, juste: function (v) { return v === q.r; }, aide: function () { return q.a; } };
}
function qBissextile(alea, g) {
  var a, liste, base;
  if (g === 'laquelle') {
    base = 4 * ent(alea, 506, 515);   // 2024 à 2060
    liste = [base, base + pris(alea, [1, 2, 3]), base - pris(alea, [1, 2, 3]), base + pris(alea, [5, 6, 7])];
    return {
      type: 'choix', genre: 'bissextile-laquelle', donnees: { annees: liste.slice() }, reponse: base, colonnes: 2,
      texte: 'Laquelle de ces années est <b>bissextile</b> ?',
      options: melange(alea, liste).map(function (x) { return { t: String(x), v: x, ok: x === base }; }),
      aide: function (v) { return 'Une année bissextile revient tous les 4 ans : 2024, 2028, 2032… ' + base + ' en fait partie (' + base + ' = 4 × ' + base / 4 + ')' + (v ? ', pas ' + v : '') + '.'; }
    };
  }
  a = ent(alea, 2024, 2040);
  if (g === 'annee') return {
    type: 'nombre', genre: 'bissextile-annee', donnees: { a: a }, reponse: joursDeLAnnee(a), chiffres: 3,
    texte: 'Combien de jours compte l’année <b>' + a + '</b> ?',
    juste: function (v) { return v === joursDeLAnnee(a); },
    aide: function () { return bissextile(a) ? a + ' est bissextile (' + a + ' = 4 × ' + a / 4 + ') : février a 29 jours et l’année en compte <b>366</b>.' : a + ' n’est pas bissextile : c’est une année ordinaire de <b>365 jours</b>. La bissextile la plus proche est ' + (bissextile(a + 1) ? a + 1 : bissextile(a - 1) ? a - 1 : a + 2) + '.'; }
  };
  return qJoursDansMois(alea, true);
}

/* ---- les saisons et la frise ---- */
function qSaisonDe(alea) {
  var m, j;
  do { m = ent(alea, 1, 12); j = ent(alea, 1, joursDuMois(2025, m)); } while (m % 3 === 0 && j >= 17 && j <= 25);   // on évite les jours où la saison change
  var s = saison(m, j), d = DEBUTS[s], f = DEBUTS[(s + 1) % 4];
  return {
    type: 'choix', genre: 'saisonDe', donnees: { m: m, j: j }, reponse: s, colonnes: 2, date: { m: m, j: j },
    texte: 'En France, en quelle saison tombe le <b>' + quantieme(j) + ' ' + MOIS[m - 1] + '</b> ?',
    options: SAISONS.map(function (n, i) { return { t: n, v: i, ok: i === s, saison: i }; }),
    aide: function () { return 'En France, ' + (s === 1 || s === 2 || s === 3 ? 'l’' : 'le ') + SAISONS[s] + ' commence vers le ' + d.j + ' ' + MOIS[d.m - 1] + ' et dure jusque vers le ' + f.j + ' ' + MOIS[f.m - 1] + ' : le ' + quantieme(j) + ' ' + MOIS[m - 1] + ' est ' + (s === 0 ? 'au' : 'en') + ' <b>' + SAISONS[s] + '</b>.'; }
  };
}
function qFrise(alea, g) {
  var n = ent(alea, 2015, 2021), age = ent(alea, 3, 9), an = n + age;
  if (g === 'annee') return {
    type: 'nombre', genre: 'frise-annee', donnees: { n: n, age: age }, reponse: an, chiffres: 4, naissance: n,
    texte: 'Timi est né en <b>' + n + '</b>. En quelle année fête-t-il ses <b>' + age + ' ans</b> ?',
    juste: function (v) { return v === an; },
    aide: function () { return 'À chaque anniversaire, une année de plus : ' + n + ' + ' + age + ' = <b>' + an + '</b>.'; }
  };
  return {
    type: 'nombre', genre: 'frise-age', donnees: { n: n, an: an }, reponse: age, chiffres: 2, naissance: n,
    texte: 'Timi est né en <b>' + n + '</b>. Quel âge a-t-il le jour de son anniversaire en <b>' + an + '</b> ?',
    juste: function (v) { return v === age; },
    aide: function () { return 'On compte les années depuis sa naissance : ' + an + ' − ' + n + ' = <b>' + age + ' ans</b>.'; }
  };
}

var D = {
  JOURS: JOURS, MOIS: MOIS, SAISONS: SAISONS, DEBUTS: DEBUTS, BOSSES: BOSSES,
  bissextile: bissextile, joursDuMois: joursDuMois, joursDeLAnnee: joursDeLAnnee, rang: rang, date: date, jourSemaine: jourSemaine, plus: plus, ecart: ecart,
  saison: saison, saisonLe: saisonLe, debutSaison: debutSaison, EXACT_DE: AN0, EXACT_A: AN0 + EXACT[0].length - 1, ecrire: ecrire, quantieme: quantieme, nieme: nieme, de: de, ent: ent, pris: pris, melange: melange,
  qJourDu: qJourDu, qNieme: qNieme, qCombien: qCombien, qPlusTard: qPlusTard, qPremierSuivant: qPremierSuivant, qVoisin: qVoisin, qEntre: qEntre,
  qJoursDansMois: qJoursDansMois, qRangMois: qRangMois, qRangJour: qRangJour, qDuree: qDuree, qBissextile: qBissextile, qSaisonDe: qSaisonDe, qFrise: qFrise
};
if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Dates = D;
})(typeof window !== 'undefined' ? window : this);
