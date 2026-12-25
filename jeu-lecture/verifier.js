// node verifier.js [chemin d'une liste de mots français, un par ligne ou tableau JSON]
// Vérifie les réserves d'exercices de La fabrique des syllabes : une seule bonne réponse, des syllabes qui recomposent le mot,
// des images qui existent, une aide pour chaque erreur. Avec un dictionnaire, vérifie aussi que chaque mot existe
// et qu'aucune mauvaise réponse ne fabrique un vrai mot. Sort avec le code 1 au premier souci.
'use strict';
var L = require('./grands.js'), D = require('./dessins.js'), fs = require('fs');
var soucis = 0, vus = 0;
function souci(t) { soucis++; console.log('  ECHEC ' + t); }
function verif(ok, t) { if (!ok) souci(t); }

var dico = null;
if (process.argv[2]) {
  var brut = fs.readFileSync(process.argv[2], 'utf8');
  dico = new Set((brut.trim().charAt(0) === '[' ? JSON.parse(brut) : brut.split(/\r?\n/)).map(function (m) { return m.trim().toLowerCase(); }));
  console.log('dictionnaire : ' + dico.size + ' formes');
}
var HORS_DICO = { 'œuf': 1, 'sœur': 1, 'igloo': 1 };   // absents de certaines listes (ligature, mot d'emprunt) : vérifiés à la main
function existe(m) { m = m.toLowerCase().replace(/[.,!?]/g, '').replace(/^(l|d|j|n|s)’/, ''); return !dico || dico.has(m) || HORS_DICO[m]; }
function inconnu(m) { return !dico || !dico.has(m.toLowerCase()); }

// un tirage reproductible
function hasard(graine) { var a = graine >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; }
function permutations(l, n) { if (!n) return [[]]; var out = []; l.forEach(function (x, i) { permutations(l.slice(0, i).concat(l.slice(i + 1)), n - 1).forEach(function (p) { out.push([x].concat(p)); }); }); return out; }

console.log('images');
Object.keys(L.IMAGES).forEach(function (n) {
  var im = L.IMAGES[n];
  verif(D.a(n), n + ' : pas de dessin');
  verif(im[2].replace(/-/g, '') === im[0], n + ' : les syllabes « ' + im[2] + ' » ne recomposent pas « ' + im[0] + ' »');
  verif(existe(im[0]), n + ' : « ' + im[0] + ' » absent du dictionnaire');
  verif(L.SONS[im[3]], n + ' : son initial inconnu ' + im[3]);
  var p = im[0].charAt(0).replace('î', 'i');
  verif(im[3] === p || (im[3] === 'ch' && im[0].slice(0, 2) === 'ch'), n + ' : le son ' + im[3] + ' ne correspond pas à la première lettre de ' + im[0]);
  verif(im[4] === 0 || im[4] === im[2].split('-').length, n + ' : ' + im[4] + ' syllabes annoncées, ' + im[2]);
  verif(im[4] === 0 || !/[^éu]e$/.test(im[0]), n + ' : mot en e muet utilisé pour compter');
});
Object.keys(L.SONS).forEach(function (s) { if (L.SONS[s][2]) verif(L.sonDe(L.SONS[s][2]) === s, 'son ' + s + ' : l’exemple ' + L.SONS[s][2] + ' ne commence pas par ce son'); });
Object.keys(L.MOTS2).forEach(function (n) {   // la deuxième aide désigne chaque caisse par sa première lettre : elles doivent toutes différer
  var t = L.syll(n).concat([L.MOTS2[n]]).map(function (x) { return x.charAt(0); });
  verif(new Set(t).size === t.length, 'mot de deux syllabes ' + n + ' : deux caisses commencent par la même lettre');
});
Object.keys(L.ATTAQUES).forEach(function (n) { verif(L.syll(n)[0] === L.ATTAQUES[n], 'attaque ' + n + ' : ' + L.ATTAQUES[n] + ' n’est pas la première syllabe'); });
['z', 'ss', 's'].forEach(function (b) { L.S[b].forEach(function (m) {
  verif(existe(m), 's/z : « ' + m + ' » absent du dictionnaire');
  verif(m.split('s').length === (b === 'ss' ? 3 : 2), 's/z : « ' + m + ' » doit contenir un seul groupe de s');
  verif(L.bruitDuS(m) === (b === 'z' ? 'z' : 's'), 's/z : la règle donne ' + L.bruitDuS(m) + ' pour « ' + m + ' », rangé dans ' + b);
}); });
L.PHRASES.forEach(function (p) {
  var m = p.split(' ');
  verif(/^[A-Z]/.test(m[0]) && m.slice(1).every(function (x) { return !/^[A-ZÀ-Ý]/.test(x); }), 'phrase « ' + p + ' » : une seule majuscule, au début');
  verif(/\.$/.test(p) && m.slice(0, -1).every(function (x) { return !/\./.test(x); }), 'phrase « ' + p + ' » : un seul point, à la fin');
  m.forEach(function (x) { verif(existe(x), 'phrase « ' + p + ' » : « ' + x + ' » absent du dictionnaire'); });
});

// une seule lettre muette par mot : pas de consonne double, pas de e final, et le h ne se cache pas dans un mot qui a déjà une autre lettre muette
L.MUETTES.forEach(function (d) {
  var m = d[0], reste = m.slice(0, d[1]) + m.slice(d[1] + 1);
  verif(!/([b-df-hj-np-tv-z])\1/.test(m), 'lettre muette : « ' + m + ' » a une consonne double, dont une ne s’entend pas non plus');
  verif(!/[^é]e$/.test(m), 'lettre muette : le e final de « ' + m + ' » est muet aussi');
  verif(!/[tdsxzp]$/.test(reste) || ['sept', 'huit'].indexOf(m) >= 0, 'lettre muette : la fin de « ' + m + ' » est muette aussi');
});
// un indice ne doit pas contenir le mot à trouver
L.MOTS3.forEach(function (d) { verif(d[2].toLowerCase().indexOf(d[0].replace(/-/g, '')) < 0, 'indice de ' + d[0] + ' : il donne le mot'); });

Object.keys(L.COMME).forEach(function (g) { verif(L.COMME[g].indexOf(g) >= 0 && existe(L.COMME[g]), 'écriture ' + g + ' : le mot repère « ' + L.COMME[g] + ' » ne la contient pas'); });
L.MUETTES.forEach(function (d) {
  var l = d[0].charAt(d[1]);
  verif('tpsdzgclhx'.indexOf(l) >= 0, 'lettre muette « ' + l + ' » de ' + d[0] + ' : une voyelle ne peut pas être la lettre muette ici');
  if (d[2]) verif(d[2].indexOf(d[0]) === 0 && d[2].length > d[0].length, 'lettre muette : « ' + d[2] + ' » ne prolonge pas « ' + d[0] + ' », on n’y entend pas son ' + l);
});
// les machines des 4 ans qui apprennent des lettres : chaque lettre nouvelle revient assez souvent
[[0, ['a', 'i', 'o']], [1, ['u', 'é']], [3, ['m', 'l', 's', 'r']], [4, ['p', 't', 'f', 'v', 'b', 'n']]].forEach(function (c) {
  var r = L.ETAPES[4].filter(function (e) { return e.memo === c[0]; })[0].reserve(hasard(c[0] + 1));
  c[1].forEach(function (x) { verif(r.filter(function (e) { return e.montre.son === x; }).length >= 2, 'machine ' + (c[0] + 1) + ' des 4 ans : la lettre ' + x + ' n’est presque jamais demandée'); });
});

function controle(age, n, e) {
  var ou = age + ' ans, étape ' + (n + 1) + ', ' + e.id + ' : ';
  verif(e.id && e.court && e.dit && typeof e.aide === 'function' && e.fin && e.fin.dit, ou + 'champ manquant');
  verif(!/\[[^\]]*\]/.test(L.parle(e.dit)) && !/undefined|NaN|[\[\]{}]/.test(L.parle(e.dit) + L.affiche(e.dit) + L.affiche(e.court) + L.parle(e.fin.dit) + L.affiche(e.fin.dit)), ou + 'consigne mal formée : ' + e.dit);
  var m = e.montre || {};
  if (m.recit) verif(m.recit.length <= 112 && /[.!?]$/.test(m.recit) !== /^(expression|racine)/.test(e.id) && (m.recit.match(/\*/g) || []).length % 2 === 0, ou + 'texte trop long ou mal ponctué (' + m.recit.length + ')');
  if (age === 9 && e.options) e.options.forEach(function (o) { verif(o.v.length <= 34, ou + 'réponse trop longue : ' + o.v); });
  if (m.image) verif(D.a(m.image), ou + 'image inconnue ' + m.image);
  if (e.fin.image) verif(D.a(e.fin.image), ou + 'image inconnue ' + e.fin.image);
  function aideOk(t) { verif(typeof t === 'string' && t.length > 15 && !/undefined|NaN|[\[\]{}]/.test(L.parle(t) + L.affiche(t)), ou + 'aide mal formée : ' + t); }
  if (e.k === 'choix') {
    var bons = e.options.filter(function (o) { return o.ok; }), cles = e.options.map(function (o) { return JSON.stringify(o.v).toLowerCase(); });
    verif(bons.length === 1, ou + bons.length + ' bonnes réponses');
    verif(e.options.length >= 3 && e.options.length <= (age === 4 ? 3 : 4), ou + 'trois choix à 4 ans, trois ou quatre à 7 ans');
    if (age === 4) e.options.forEach(function (o) {   // à 4 ans, on ne propose que des lettres déjà présentées
      var connues = L.CONNUES[L.ETAPES[4][n].memo] || L.CONNUES[4];
      if (o.k === 'lettre' || o.k === 'syll') o.v.toLowerCase().split('').forEach(function (x) { verif(connues.indexOf(x) >= 0, ou + 'la lettre « ' + x + ' » est proposée avant d’avoir été présentée'); });
    });
    verif(new Set(cles).size === cles.length, ou + 'deux choix identiques ' + cles.join(' '));
    e.options.forEach(function (o) {
      if (o.k === 'image') verif(D.a(o.v), ou + 'image inconnue ' + o.v);
      if (o.k === 'scene') o.v.forEach(function (p) { verif(D.a(p[0]), ou + 'image inconnue ' + p[0]); });
      if (!o.ok) aideOk(e.aide(o.v, o));
    });
    if (m.son && e.options[0].k === 'image') {   // un seul dessin commence par le son demandé
      verif(e.options.filter(function (o) { return L.sonDe(o.v) === m.son; }).length === 1 && L.sonDe(bons[0].v) === m.son, ou + 'plusieurs dessins commencent par ' + m.son);
    }
    if (m.son && e.options[0].k === 'lettre') verif(bons[0].v.toLowerCase() === m.son && L.sonDe(m.image) === m.son, ou + 'la lettre ne correspond pas au son');
    if (m.image && !m.son && e.options[0].k === 'lettre') verif(bons[0].v === L.sonDe(m.image), ou + 'mauvaise initiale');
    if (/^attaque/.test(e.id)) verif(L.mot(m.image).indexOf(bons[0].v) === 0 && e.options.filter(function (o) { return L.mot(m.image).indexOf(o.v) === 0; }).length === 1, ou + 'plusieurs syllabes ouvrent le mot');
    if (m.trou) {
      verif(m.trou[0] + e.rep + m.trou[1] === e.mot, ou + 'le trou ne recompose pas ' + e.mot);
      verif(existe(e.mot), ou + '« ' + e.mot + ' » absent du dictionnaire');
      e.faux.forEach(function (f) { verif(inconnu(f), ou + 'la mauvaise réponse « ' + f + ' » est un vrai mot'); });
      if (/^mbp/.test(e.id)) {   // la règle elle-même : m devant m, b, p et seulement là
        var suite = m.trou[1].charAt(0), devant = 'mbp'.indexOf(suite) >= 0;
        verif(suite && devant === /m$/.test(e.rep), ou + 'règle m/b/p contredite par ' + e.mot);
      }
    }
    if (e.vrais) { e.vrais.forEach(function (v) { verif(existe(v), ou + '« ' + v + ' » devrait être un vrai mot'); }); e.faux.forEach(function (f) { verif(inconnu(f), ou + '« ' + f + ' » est un vrai mot'); }); }
  } else if (e.k === 'compte') {
    verif(e.n === e.syllabes.length && e.n >= 1 && e.n <= 4, ou + 'compte incohérent'); aideOk(e.aide());
  } else if (e.k === 'assemble') {
    var sol = e.solution.join('|');
    verif(e.solution.every(function (s) { return e.tuiles.indexOf(s) >= 0; }) && e.tuiles.length >= e.solution.length, ou + 'il manque une étiquette');
    if (e.genre !== 'mot') verif(e.tuiles.length > e.solution.length, ou + 'pas d’étiquette en trop');
    if (e.genre === 'mot') { verif(e.solution.join(' ') === e.phrase, ou + 'la phrase ne se recompose pas'); verif(e.tuiles.join(' ') !== e.phrase, ou + 'phrase déjà dans l’ordre'); }
    if (e.genre === 'syll') {
      var cible = e.mot || L.mot(m.image);
      verif(e.solution.join('') === cible, ou + 'les syllabes ne recomposent pas ' + cible);
      verif(existe(cible), ou + '« ' + cible + ' » absent du dictionnaire');
      permutations(e.tuiles, e.solution.length).forEach(function (p) { if (p.join('|') !== sol) verif(inconnu(p.join('')) && p.join('') !== cible, ou + 'un autre mot se fabrique : ' + p.join('-')); });
    }
    if (e.genre === 'lettre') e.tuiles.forEach(function (x) { verif(L.CONNUES[4].indexOf(x) >= 0, ou + 'lettre inconnue à souder : ' + x); });
    if (e.genre === 'lettre') verif(e.solution.join('') === m.cible && new Set(e.tuiles).size === 4, ou + 'soudure incohérente');
    for (var r = 0; r < e.solution.length; r++) { aideOk(e.aide(1, r)); aideOk(e.aide(2, r)); }
  } else if (e.k === 'muette') {
    verif(existe(e.mot), ou + '« ' + e.mot + ' » absent du dictionnaire');
    verif(e.rang >= 0 && e.rang < e.mot.length && e.fin.mot.join('') === e.mot, ou + 'rang de la lettre muette');
    for (var j = 0; j < e.mot.length; j++) if (j !== e.rang) { aideOk(e.aide(j, 1)); aideOk(e.aide(j, 2)); }
  } else if (e.k === 'tri') {
    verif(e.cartes.length === 3 && new Set(e.cartes.map(function (c) { return c.mot; })).size === 3, ou + 'trois mots différents');
    verif((e.bacs ? e.bacs.map(function (b) { return b[0]; }) : ['s', 'z']).every(function (b) { return e.cartes.some(function (c) { return c.bac === b; }); }), ou + 'les deux bruits doivent être présents');
    e.cartes.forEach(function (c) { verif(e.bacs ? e.bacs.some(function (b) { return b[0] === c.bac; }) && c.vu.join('') === c.mot : c.bac === L.bruitDuS(c.mot), ou + 'mauvais bac pour ' + c.mot); aideOk(e.aide([c.mot])); });
  } else souci(ou + 'genre inconnu ' + e.k);
}

// le troisième atelier : pas de mot dans les deux bacs, les lettres en rouge sont bien dans le mot, et l'on applique la règle quand il y en a une
L.G9.BRUITS.forEach(function (b) {
  var tous = b[2][2].concat(b[3][2]); verif(new Set(tous).size === 10, 'bruits ' + b[0] + ' : un mot en double');
  tous.forEach(function (m, i) {
    verif(m.split(b[1]).length === 2, 'bruits ' + b[0] + ' : « ' + m + ' » doit contenir « ' + b[1] + ' » une seule fois');
    if (b[0] === 'ent') verif(/^(ils|elles) /.test(m) === i < 5, 'bruits ent : ' + m);
    if (b[0] === 'x') verif(/^ex[aeiouéh]/.test(m) === i >= 5, 'bruits x : ' + m);
    if (b[0] === 'ill') verif(/^(ville|mill|tranquille|villa)/.test(m) === i >= 5, 'bruits ill : ' + m);
  });
});
L.G9.MORCEAUX.forEach(function (d) { verif(d[2].toLowerCase().indexOf(d[0].replace(/-/g, '')) < 0, 'indice de ' + d[0] + ' : il donne le mot'); });
L.G9.SAVANTES.forEach(function (d) { verif(d[0].split(d[1]).length === 2 && d[2].indexOf(d[1]) < 0, 'lettres savantes : ' + d[0]); });

[4, 7, 9].forEach(function (age) {
  console.log(age + ' ans');
  verif(L.ETAPES[age].length >= 10, 'moins de dix étapes');
  verif(L.ETAPES[age].map(function (e) { return e.memo; }).sort(function (x, y) { return x - y; }).every(function (m, i) { return m === i; }), 'chaque machine garde sa propre case dans la sauvegarde');
  if (age === 4) verif(L.ETAPES[4].findIndex(function (e) { return /^Défi/.test(e.titre); }) === 7, 'les défis des 4 ans ne viennent qu’après les sept premières machines');
  L.ETAPES[age].forEach(function (et, n) {
    var ids = {}, tailles = [];
    for (var g = 1; g <= 40; g++) {
      var r = et.reserve(hasard(g * 7919 + n)), les = {};
      tailles.push(r.length);
      r.forEach(function (e) { verif(!les[e.id], et.titre + ' : identifiant en double ' + e.id); les[e.id] = 1; ids[e.id] = 1; controle(age, n, e); vus++; });
    }
    var mini = Math.min.apply(null, tailles), nb = Object.keys(ids).length;
    verif(mini >= et.but * 1.5, et.titre + ' : réserve trop courte (' + mini + ' pour ' + et.but + ' à réussir)');
    verif(et.titre && et.lecon && et.signe && !/\[[^\]]*\]/.test(L.parle(et.lecon)), et.titre + ' : leçon manquante');
    verif(et.retiens && et.retiens.length > 20 && !/undefined|[\[\]{}]/.test(L.parle(et.retiens) + L.affiche(et.retiens)), et.titre + ' : pas de phrase à retenir');
    console.log('  ' + (soucis ? '  ' : 'ok ') + (n + 1) + '. ' + et.titre + ' : ' + nb + ' exercices en réserve, ' + et.but + ' à réussir du premier coup');
  });
});
console.log(vus + ' exercices fabriqués et contrôlés' + (dico ? ', mots vérifiés au dictionnaire' : ' (sans dictionnaire : passer une liste de mots en argument pour vérifier les vrais et les faux mots)'));
console.log(soucis ? soucis + ' souci(s)' : 'Tout est bon.');
process.exit(soucis ? 1 : 0);
