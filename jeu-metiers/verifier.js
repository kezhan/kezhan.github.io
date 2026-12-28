// node verifier.js : prouve que chaque mission des deux âges a une solution, et une seule par tour ; que chaque erreur possible
// a son aide ; que chaque dessin demandé existe ; que les calculs tombent juste ; et que chaque métier montre une femme et un homme.
// Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var D = require('./grands.js'), A = require('./dessins-grands.js');
var soucis = 0;
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok    ' : '  ECHEC ') + texte); }
function dessin(spec) { return A.existe(spec, D.GENS); }
function uniques(t) { return t.every(function (x, i) { return t.indexOf(x) === i; }); }
// une expression de calcul : des chiffres et + - * / ( ) seulement
function calculer(e) { if (!/^[0-9+\-*\/() ]+$/.test(e)) return NaN; return Function('"use strict";return (' + e + ')')(); }

var vus = {};   // métier → { f, m } : combien de fois chacun est le personnage d'un tour
function compte(spec) { var m = spec.split(':'); vus[m[0]] = vus[m[0]] || { f: 0, m: 0 }; vus[m[0]][m[1]]++; }

function verifierTour(brut, age) {
  var t = D.tour(brut), pb = [];
  if (!t) return ['type de tour inconnu : ' + brut.t];
  if (!t.consigne) pb.push('pas de consigne');
  if (brut.qui) compte(brut.qui);
  if (brut.t === 'qui') compte(brut.bon);
  if (t.type === 'choix') {
    var bons = t.options.filter(function (o) { return o.bon; });
    if (bons.length !== 1) pb.push(bons.length + ' bonnes réponses au lieu d’une');
    if (t.options.length < 3 || t.options.length > 4) pb.push(t.options.length + ' réponses');
    if (!uniques(t.options.map(function (o) { return o.cle; }))) pb.push('réponses en double');
    t.options.forEach(function (o) {
      if (!o.bon && !o.aide) pb.push('pas d’aide pour ' + o.cle);
      if (o.art && !dessin(o.art)) pb.push('dessin manquant ' + o.art);
      if (!o.art && !o.mot) pb.push('réponse vide ' + o.cle);
    });
    if (t.scene && !dessin(t.scene)) pb.push('dessin manquant ' + t.scene);
    if (!t.bravo) pb.push('pas d’explication finale');
    // aucune autre réponse ne doit être juste elle aussi
    if (brut.t === 'outil') { var k = brut.qui.split(':')[0]; brut.autres.forEach(function (a) { if (D.OUTILS[a].pour.indexOf(k) >= 0) pb.push(a + ' sert aussi à ce métier'); });
      if (D.OUTILS[brut.bon].pour.indexOf(k) < 0) pb.push(brut.bon + ' n’est pas un outil de ce métier'); }
    if (brut.t === 'lieu') { var q = D.qui(brut.qui); if (!q.metier.lieu) pb.push('ce métier n’a pas de lieu'); brut.autres.forEach(function (a) { if (D.LIEUX[a].metier === q.cle) pb.push(a + ' est aussi son lieu'); }); }
    if (brut.t === 'qui') { var b = brut.bon.split(':')[0]; brut.autres.forEach(function (a) { if (a.split(':')[0] === b) pb.push(a + ' fait le même métier que la bonne réponse'); }); }
    if (brut.t === 'vocab' || brut.t === 'mot') brut.autres.forEach(function (a) { if (D.OUTILS[a].sert === D.OUTILS[brut.bon].sert) pb.push(a + ' a la même définition'); });
    if (brut.bon === 'filplomb' && brut.autres.indexOf('niveau') >= 0) pb.push('un niveau à bulle peut aussi vérifier qu’un mur est vertical');
    if (age === 4 && t.mots) pb.push('des mots à lire à 4 ans');
    if (age === 4) t.options.forEach(function (o) { if (!(o.dit || o.nom)) pb.push('dessin sans nom à dire : ' + o.cle); });
  } else if (t.type === 'habiller') {
    var bonsH = t.items.filter(function (o) { return o.bon; });
    if (bonsH.length < 3) pb.push('trop peu d’habits');
    if (!uniques(bonsH.map(function (o) { return o.partie; })) || bonsH.some(function (o) { return ['chapeau', 'haut', 'gants', 'pieds'].indexOf(o.partie) < 0; })) pb.push('deux habits pour la même partie du corps, ou partie inconnue');
    t.items.forEach(function (o) { if (!o.aide) pb.push('pas d’explication pour ' + o.cle); if (!dessin(o.art)) pb.push('dessin manquant ' + o.art); });
    if (t.items.length === bonsH.length) pb.push('aucun intrus');
  } else if (t.type === 'ordre') {
    if (t.etapes.length < 3 || t.etapes.length > 6) pb.push(t.etapes.length + ' étapes');
    if (!uniques(t.etapes.map(function (e) { return e.mot; })) || !uniques(t.etapes.map(function (e) { return e.art; }))) pb.push('deux étapes identiques : l’ordre ne serait pas unique');
    t.etapes.forEach(function (e) { if (!e.car) pb.push('pas d’aide pour « ' + e.mot + ' »'); if (!dessin(e.art)) pb.push('dessin manquant ' + e.art); });
    if (age === 4 && t.etapes.length > 3) pb.push('trop d’étapes à 4 ans');
  } else if (t.type === 'tri') {
    if (t.cartes.length < 6 || t.cartes.length > 8) pb.push(t.cartes.length + ' cartes');
    t.bacs.forEach(function (b) { if (t.cartes.filter(function (c) { return c.bac === b.id; }).length < 2) pb.push('bac presque vide : ' + b.nom); });
    if (!uniques(brut.cartes.map(function (c) { return c.mot; }))) pb.push('deux cartes identiques');
    brut.cartes.forEach(function (c) { if (!c.car) pb.push('pas d’aide pour ' + c.mot); if (!dessin(c.art)) pb.push('dessin manquant ' + c.art); if (!t.bacs.some(function (b) { return b.id === c.bac; })) pb.push('bac inconnu ' + c.bac); });
  } else if (t.type === 'calcul') {
    if (!dessin(t.scene)) pb.push('dessin manquant ' + t.scene);
    var v = calculer(t.calc);
    if (v !== t.rep) pb.push(t.calc + ' = ' + v + ', pas ' + t.rep);
    if (!(Number.isInteger(t.rep) && t.rep >= 0 && t.rep <= 9999)) pb.push('réponse impossible à taper');
    if (!t.aides || t.aides.length < 2) pb.push('pas assez d’aides');
    else if (t.aides[t.aides.length - 1].indexOf('Tape ' + t.rep + '.') < 0) pb.push('la dernière aide ne mène pas à la réponse');
    // tous les nombres de l'énoncé servent au calcul, et aucun ne manque
    var enonce = (t.consigne.match(/\d+/g) || []).map(Number).sort().join(','), calc = (t.calc.match(/\d+/g) || []).map(Number).sort().join(',');
    if (age !== 9 && brut.calc !== '3*(8/4)' && brut.calc !== '7+2*7' && enonce !== calc) pb.push('les nombres de l’énoncé (' + enonce + ') ne sont pas ceux du calcul (' + calc + ')');
    if (age === 4) pb.push('un calcul à 4 ans');
    if (age === 9 && !brut.libre) { var dits = (t.consigne.match(/\d+/g) || []).map(Number), sus = [1, 2, 60, 100].concat(dits); (t.calc.match(/\d+/g) || []).map(Number).forEach(function (x) { if (sus.indexOf(x) < 0) pb.push('le nombre ' + x + ' n’est pas dans l’énoncé'); }); }
  }
  return pb;
}

[4, 7, 9].forEach(function (age) {
  var L = D[age];
  console.log('série ' + age + ' : ' + L.length + ' missions');
  dit(L.length >= 8, 'au moins 8 missions');
  dit(uniques(L.map(function (m) { return m.id; })) && uniques(L.map(function (m) { return m.lieu; })), 'chaque mission a son nom et sa maison dans la ville');
  L.forEach(function (m, i) {
    var pb = []; if (!A.PLAN[m.lieu]) pb.push('lieu inconnu sur le plan : ' + m.lieu);
    m.tours.forEach(function (t, j) { verifierTour(t, age).forEach(function (p) { pb.push('tour ' + (j + 1) + ' : ' + p); }); });
    // les variantes tirées au sort d'une partie à l'autre : mêmes exigences, et la partie garde tous ses tours
    var sauve = JSON.stringify(vus);
    for (var r = 0; r < 150; r++) {
      var P = D.partie(m);
      if (P.length !== m.tours.length) pb.push('une partie perd des tours');
      m.tours.forEach(function (t, j) { if ((t.t === 'ordre' || t.t === 'qcm' || t.t === 'tri') && P[j].t !== t.t) pb.push('une suite à ranger a changé de place'); });
      P.forEach(function (t) { verifierTour(t, age).forEach(function (p) { if (pb.indexOf('variante : ' + p) < 0) pb.push('variante : ' + p); }); });
    }
    vus = JSON.parse(sauve);
    dit(!pb.length, (i + 1) + '. ' + m.titre + ' : ' + m.tours.length + ' tour' + (m.tours.length > 1 ? 's' : '') + ', ' + m.tours.map(function (t) { return t.t; }).filter(function (x, k, a) { return a.indexOf(x) === k; }).join(' + ') + (pb.length ? ' → ' + pb.join(' ; ') : ''));
  });
});

// la tournée : le tour annoncé le plus court l'est vraiment, et il est seul
for (var z = 0; z < 60; z++) D[9].filter(function (m) { return m.id === 'tournee'; })[0].tours.filter(function (t) { return t.gen && t.t === 'qcm'; }).forEach(function (t) {
  var g = t.gen(), b = D.boucles(g.scene.split(':').slice(2).map(Number)); if (!(b[0].km < b[1].km && g.options[0].mot === b[0].nom)) dit(false, 'tournée ambiguë ' + g.scene); });

console.log('Autant de femmes que d’hommes');
var F = 0, H = 0;
Object.keys(D.METIERS).forEach(function (k) {
  var v = vus[k] || { f: 0, m: 0 }; F += v.f; H += v.m;
  dit(v.f > 0 && v.m > 0 && Math.abs(v.f - v.m) <= 1, D.METIERS[k].f + ' / ' + D.METIERS[k].m + ' : ' + v.f + ' femme' + (v.f > 1 ? 's' : '') + ', ' + v.m + ' homme' + (v.m > 1 ? 's' : ''));
});
dit(F === H, 'en tout : ' + F + ' femmes, ' + H + ' hommes');
var hf = D.HEROS.filter(function (h) { return h[1] === 'f'; }).length, pf = D.PASSANTS.filter(function (h) { return h[1] === 'f'; }).length;
dit(hf * 2 === D.HEROS.length && Math.abs(pf * 2 - D.PASSANTS.length) <= 1, 'à l’accueil ' + hf + ' femmes sur ' + D.HEROS.length + ', dans les rues ' + pf + ' sur ' + D.PASSANTS.length);

// le moment « comprendre l'autre » (autre.html)
var autre = require('../joueurs/outils/autre-verifier.js')(__dirname);
dit(!autre.length, 'le moment « La machine qui fait peur »' + (autre.length ? ' : ' + autre.join(' ; ') : ''));

console.log(soucis ? soucis + ' souci(s).' : 'Tout est bon.');
process.exit(soucis ? 1 : 0);
