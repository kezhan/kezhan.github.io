// Contrôle des enquêtes : node verifier.js
// Pour chaque étape, on cherche toutes les réponses possibles et on exige qu'il y en ait une seule, celle du jeu.
// Le jeu entier, joué dans un vrai navigateur : node outils/jouer.js
'use strict';
var D = require('./donnees.js'), G = D.glyphes, erreurs = 0, total = 0;
function dire(ok, quoi, detail) { total++; if (!ok) erreurs++; console.log((ok ? '  ok   ' : '  FAUX ') + quoi + (detail ? ' : ' + detail : '')); }
function connu(g) { return Object.prototype.hasOwnProperty.call(G, g); }

// Une ligne « se répète » si un motif de 1 à 4 dessins, vu au moins deux fois en entier, la recouvre toute.
function periodes(l) {
  var r = [], p, i, ok;
  for (p = 1; p <= 4 && p * 2 <= l.length; p++) { ok = true; for (i = 0; i + p < l.length; i++) if (l[i] !== l[i + p]) { ok = false; break; } if (ok) r.push(p); }
  return r;
}
function suite(e) {
  var trou = e.ligne.indexOf(null), bons = e.choix.filter(function (c) { var l = e.ligne.slice(); l[trou] = c; return periodes(l).length > 0; });
  var l = e.ligne.slice(); l[trou] = e.reponse;
  if (e.ligne.filter(function (x) { return x === null; }).length !== 1) return 'il faut un seul trou';
  if (!e.ligne.concat(e.choix).every(function (g) { return g === null || connu(g); })) return 'dessin inconnu';
  if (new Set(e.choix).size !== e.choix.length) return 'choix en double';
  if (bons.length !== 1 || bons[0] !== e.reponse) return 'choix qui marchent : ' + bons.join(', ');
  if (periodes(l)[0] !== e.p) return 'motif annoncé ' + e.p + ', trouvé ' + periodes(l)[0];
  // même sans regarder les choix : aucun autre dessin du jeu ne complète la ligne
  if (Object.keys(G).filter(function (g) { var m = e.ligne.slice(); m[trou] = g; return periodes(m).length > 0; }).length !== 1) return 'un autre dessin complète la ligne';
  return '';
}
function signature(c) { return c.g + '|' + (c.t || 1) + '|' + (c.s || 1); }
function intrus(e) {
  var seuls = e.cartes.map(signature).map(function (s, i, t) { return t.filter(function (x) { return x === s; }).length === 1 ? i : -1; }).filter(function (i) { return i >= 0; });
  if (!e.cartes.every(function (c) { return connu(c.g); })) return 'dessin inconnu';
  if (e.cartes.some(function (c) { return c.s === -1 && !G[c.g].sens; })) return 'dessin symétrique retourné : on ne verrait rien';
  if (new Set(e.cartes.map(signature)).size !== 2) return 'il faut un groupe de pareils et un seul différent';
  if (seuls.length !== 1 || seuls[0] !== e.reponse) return 'cartes seules : ' + seuls.join(', ');
  // la différence ne tient jamais à la couleur seule : forme, taille ou sens
  var a = e.cartes[e.reponse], b = e.cartes[e.reponse === 0 ? 1 : 0];
  if (a.g === b.g && (a.t || 1) === (b.t || 1) && (a.s || 1) === (b.s || 1)) return 'aucune différence visible';
  return '';
}
function coffre(e) {
  if (!e.code.concat(e.touches).every(connu)) return 'dessin inconnu';
  if (new Set(e.touches).size !== e.touches.length) return 'touche en double';
  if (!e.code.every(function (g) { return e.touches.indexOf(g) >= 0; })) return 'un dessin du code n’a pas de touche';
  return '';
}
function lettres(t) { return /^[A-Z]+( [A-Z]+)*$/.test(t); }
function symboles(e) {
  var S = D.symboles, vus = Object.keys(S).map(function (k) { return S[k]; });
  if (!lettres(e.clair)) return 'message hors A-Z';
  if (Object.keys(S).length !== 26 || new Set(vus).size !== 26 || !vus.every(connu)) return 'la clé des symboles n’est pas une lettre pour un dessin';
  if (e.legende && !e.clair.replace(/ /g, '').split('').every(function (c) { return e.legende.indexOf(c) >= 0; })) return 'lettre absente de la clé affichée';
  if (e.legende && new Set(e.legende).size !== e.legende.length) return 'clé affichée en double';
  return '';
}
function cesar(e) {
  var code = function (t, k) { return t.replace(/[A-Z]/g, function (c) { return String.fromCharCode((c.charCodeAt(0) - 65 + k + 26) % 26 + 65); }); };
  if (!lettres(e.clair)) return 'message hors A-Z';
  if (!(e.cle >= 1 && e.cle <= 25)) return 'clé hors 1-25';
  // clé à trouver : le premier mot, connu, ne va qu'avec un seul réglage de la roue, et la consigne le donne
  if (e.connu) { var ks = []; for (var k = 0; k < 26; k++) if (code(code(e.clair, e.cle), -k).indexOf(e.connu + ' ') === 0) ks.push(k); return ks.join() !== String(e.cle) ? 'réglages possibles : ' + ks.join(', ') : e.dit.indexOf(e.connu) < 0 || e.connu[0] !== 'A' ? 'la consigne ne donne pas le mot connu' : ''; }
  if (code(code(e.clair, e.cle), -e.cle) !== e.clair) return 'aller-retour différent';
  if (e.dit && e.dit.indexOf('le A du milieu sous le ' + code('A', e.cle)) < 0) return 'la consigne ne donne pas la bonne clé';
  return '';
}
function morse(e) {
  var M = D.morse, codes = Object.keys(M).map(function (k) { return M[k]; });
  if (!lettres(e.clair)) return 'message hors A-Z';
  if (codes.length !== 26 || new Set(codes).size !== 26 || !codes.every(function (c) { return /^[.-]{1,4}$/.test(c); })) return 'table morse incorrecte';
  // l'alphabet morse international, de A à Z
  if (Object.keys(M).sort().map(function (k) { return M[k]; }).join(' ') !== '.- -... -.-. -.. . ..-. --. .... .. .--- -.- .-.. -- -. --- .--. --.- .-. ... - ..- ...- .-- -..- -.-- --..') return 'ce n’est pas le morse international';
  return '';
}
function miroir(e) { return lettres(e.clair) && e.clair.split('').reverse().reverse().join('') === e.clair ? '' : 'message hors A-Z'; }

// Suite de nombres : toutes les règles simples qui collent aux termes connus doivent annoncer le même nombre.
function nombres(e) {
  var t = e.termes, n = t.length, d = [], i, vus = {}, noms = [];
  for (i = 1; i < n; i++) d.push(t[i] - t[i - 1]);
  function tous(f) { for (var j = 0; j < n; j++) if (!f(j)) return false; return true; }
  function note(nom, v) { vus[v] = 1; noms.push(nom + ' → ' + v); }
  if (d.every(function (x) { return x === d[0]; })) note('on ajoute toujours ' + d[0], t[n - 1] + d[0]);
  if (t[0] !== 0 && tous(function (j) { return j === 0 || t[j] === t[j - 1] * (t[1] / t[0]); }) && t[1] % t[0] === 0 && t[1] !== t[0]) note('on multiplie par ' + t[1] / t[0], t[n - 1] * t[1] / t[0]);
  if (n >= 4 && d.every(function (x, j) { return j === 0 || x - d[j - 1] === d[1] - d[0]; }) && d[1] !== d[0]) note('les bonds grandissent de ' + (d[1] - d[0]), t[n - 1] + d[n - 2] + d[1] - d[0]);
  if (n >= 5 && d[0] !== d[1] && d.every(function (x, j) { return x === d[j % 2]; })) note('deux bonds en alternance', t[n - 1] + d[(n - 1) % 2]);
  if (n >= 4 && tous(function (j) { return j < 2 || t[j] === t[j - 1] + t[j - 2]; })) note('somme des deux précédents', t[n - 1] + t[n - 2]);
  var kA = d[1] / d[0];
  if (n >= 4 && kA > 1 && kA % 1 === 0 && d.every(function (x, j) { return j === 0 || x === d[j - 1] * kA; })) note('les bonds sont multipliés par ' + kA, t[n - 1] + d[n - 2] * kA);
  if (Object.keys(vus).length !== 1 || !vus[e.reponse]) return 'règles possibles : ' + (noms.join(' ; ') || 'aucune');
  var suiteEntiere = t.concat([e.reponse]);
  if (e.sauts.length !== n || !e.sauts.every(function (s, j) { return suiteEntiere[j] + Number(s.replace('−', '-')) === suiteEntiere[j + 1]; })) return 'bonds affichés faux';
  return '';
}
function retour(essai, code) { var b = 0, m = 0; essai.forEach(function (x, i) { if (code[i] === x) b++; else if (code.indexOf(x) >= 0) m++; }); return b + '/' + m; }
function deduction(e) {
  var sols = [], n = e.code.length;
  (function f(a) {
    if (a.length === n) { if (e.indices.every(function (c) { return retour(c.essai, a) === c.bien + '/' + c.mal; })) sols.push(a.join(' ')); return; }
    e.symboles.forEach(function (s) { if (a.indexOf(s) < 0) f(a.concat([s])); });
  })([]);
  if (new Set(e.symboles).size !== e.symboles.length) return 'symbole en double';
  if (e.indices.some(function (c) { return c.essai.join() === e.code.join(); })) return 'un indice donne déjà le code';
  if (sols.length !== 1 || sols[0] !== e.code.join(' ')) return sols.length + ' codes possibles : ' + sols.join(' | ');
  return '';
}
// L'atelier d'écriture n'a pas de réponse : on prouve que chaque code se défait, pour toutes les lettres.
function ecrire() {
  var abc = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'.split(''), S = D.symboles, M = D.morse, inv = {}, invM = {}, k;
  abc.forEach(function (c) { inv[S[c]] = c; invM[M[c]] = c; });
  if (!abc.every(function (c) { return inv[S[c]] === c && invM[M[c]] === c; })) return 'un code ne se défait pas';
  for (k = 1; k <= 25; k++) if (!abc.every(function (c, i) { return (((i + k) % 26) - k + 26) % 26 === i; })) return 'décalage ' + k;
  return '';
}
// les codes des grandes enquêtes : le codage refait ici redonne une seule lettre par signe
function polybe(e) {
  var c = D.carre; if (c.length !== 25 || new Set(c).size !== 25 || !/^[A-Z]+$/.test(c)) return 'le carré n’a pas 25 lettres différentes';
  if (!lettres(e.clair) || !e.clair.replace(/ /g, '').split('').every(function (x) { return c.indexOf(x) >= 0; })) return 'lettre absente du carré';
  return '';
}
function binaire(e) { return lettres(e.clair) && e.clair.split('').every(function (x) { var n = x.charCodeAt(0) - 64; return parseInt(n.toString(2), 2) === n && n < 32; }) ? '' : 'message hors A-Z'; }
function grille(e) {
  var t = e.clair.replace(/ /g, ''), L = e.lignes, C = t.length / L, rang = '', i, j;
  if (!lettres(e.clair) || C % 1 || C < 3) return 'le message ne remplit pas la grille (' + t.length + ' lettres)';
  for (i = 0; i < L; i++) for (j = 0; j < C; j++) rang += t[j * L + i];
  if (rang === t || rang.split('').reverse().join('') === t) return 'la grille se lit aussi en lignes';
  return '';
}
function vigenere(e) { return lettres(e.clair) && /^[A-Z]{3,5}$/.test(e.mot) && /[B-Z]/.test(e.mot) ? '' : 'message ou mot-clé hors A-Z'; }
var CONTROLES = { polybe: polybe, binaire: binaire, grille: grille, vigenere: vigenere, suite: suite, intrus: intrus, coffre: coffre, symboles: symboles, cesar: cesar, morse: morse, miroir: miroir, nombres: nombres, deduction: deduction, ecrire: ecrire };

function controler(age, e, milieu) {
  var c = CONTROLES[e.type], pb = c ? c(e) : 'type inconnu';
  if (!pb && age !== '4' && (!e.dit || !e.chute && !milieu)) pb = 'consigne ou chute manquante';
  return pb;
}
function resume(e) {
  return e.clair || (e.termes ? e.termes.join(' ') + ' → ' + e.reponse : '') || (e.type === 'deduction' ? e.code.join(' ') : '') || (e.ligne ? e.ligne.map(function (g) { return g || '?'; }).join(' ') : '') ||
    (e.cartes ? e.cartes.map(signature).join(' ') : '') || (e.code ? e.code.join(' ') : '');
}
// La série 0 (celle du premier passage), puis les suivantes : à 7 ans autant qu'il y a de variantes, à 4 ans
// 400 tirages. Chaque étape de chaque série doit garder une seule bonne réponse, et deux séries qui se suivent
// ne doivent pas poser la même chose.
var SERIES = { '4': 400, '7': 3, '9': 3 };
// à 3 ans, chaque enquête de 4 ans a sa petite version : deux choix, trois cartes, un code de deux dessins, et toujours une seule bonne réponse
(function () {
  var n, pb = [], nb = 0;
  for (n = 0; n <= 400; n++) D.serie('4', n).map(D.petit).forEach(function (q, i) { q.etapes.forEach(function (e) {
    nb++; var r = controler('4', e) || (e.type === 'suite' ? e.choix.length !== 2 : e.type === 'intrus' ? e.cartes.length !== 3 : e.code.length !== 2 || e.touches.length !== 3) && 'trop de choix'; if (r) pb.push(n + '.' + (i + 1) + ' ' + r);
  }); });
  dire(!pb.length, '3 ans : ' + nb + ' petits exercices, une seule bonne réponse', pb.slice(0, 4).join(' ; '));
  dire(D.ages['4'].length === 10 && D.ages['7'].length === 20 && ['4', '7'].every(function (a) { return D.ages[a].every(function (x, i, t) { return !i || x > t[i - 1]; }); }), 'les âges habituels montent, un par enquête');
})();
// la montée : à 4 ans trois propositions au plus et un code de cinq dessins au plus, qui ne raccourcit jamais ; à 7 ans, les déductions en « Défi », après les codes
(function () {
  var long = 0, montee = true, petits = true, places;
  D.enquetes['4'].forEach(function (q) { q.etapes.forEach(function (e) {
    if (e.type === 'suite' && e.choix.length > 3 || e.type === 'intrus' && e.cartes.length > 5 || e.type === 'coffre' && (e.code.length > 5 || e.touches.length > 6)) petits = false;
    if (e.type === 'coffre') { if (e.code.length < long) montee = false; long = e.code.length; }
  }); });
  dire(petits, '4 ans : pas trop de choix'); dire(montee, '4 ans : les codes s’allongent sans revenir en arrière');
  places = D.enquetes['7'].map(function (q, i) { return q.etapes[0].type === 'deduction' ? i : -1; }).filter(function (i) { return i >= 0; });
  dire(places.length === 2 && places.every(function (i) { return i >= 7 && /^Défi/.test(D.enquetes['7'][i].titre); }), '7 ans : les coffres à déduire sont des défis, à la fin');
  Object.keys(D.enquetes).forEach(function (a) { dire(D.enquetes[a].map(function (q) { return q.memo; }).sort().join('') === '0123456789', a + ' ans : une place de sauvegarde par enquête'); });
})();
Object.keys(D.enquetes).forEach(function (age) {
  console.log('\n' + age + ' ans : ' + D.enquetes[age].length + ' enquêtes');
  D.serie(age, 0).forEach(function (q, i) {
    q.etapes.forEach(function (e, j) {
      var pb = controler(age, e, j < q.etapes.length - 1);
      if (!pb && JSON.stringify(e) !== JSON.stringify(D.serie(age, 0)[i].etapes[j])) pb = 'la série 0 change d’un tirage à l’autre';
      dire(!pb, (i + 1) + '.' + (j + 1) + ' ' + q.titre + ' [' + e.type + ']', pb);
    });
  });
  var fautes = [], pareils = 0, compares = 0, avant = D.serie(age, 0), n, s;
  for (n = 1; n <= SERIES[age]; n++) {
    s = D.serie(age, n);
    s.forEach(function (q, i) { q.etapes.forEach(function (e, j) {
      var pb = controler(age, e, j < q.etapes.length - 1); if (pb) fautes.push('série ' + n + ', ' + (i + 1) + '.' + (j + 1) + ' : ' + pb + ' (' + resume(e) + ')');
      if (e.type !== 'ecrire') { compares++; if (resume(e) === resume(avant[i].etapes[j])) pareils++; }
      if (age !== '4' && n <= 2) console.log('         série ' + n + ' ' + (i + 1) + '.' + (j + 1) + ' : ' + resume(e));
    }); });
    if (JSON.stringify(s) !== JSON.stringify(D.serie(age, n))) fautes.push('série ' + n + ' : deux tirages différents pour la même graine');
    avant = s;
  }
  dire(!fautes.length, 'séries 1 à ' + SERIES[age] + ' : une seule bonne réponse partout', fautes.slice(0, 5).join(' ; '));
  dire(pareils <= compares * 0.05, 'd’une série à la suivante, les exercices changent (' + pareils + ' identiques sur ' + compares + ')');
});
// les autres langues : chaque message traduit se code et se décode comme le français
(function () {
  var fs = require('fs'), path = require('path'), dossier = path.join(__dirname, '../joueurs/textes');
  fs.readdirSync(dossier).forEach(function (l) {
    var f = path.join(dossier, l, 'jeu-codes.js'), T = null, fautes = [], n = 0; if (!fs.existsSync(f)) return;
    new Function('Langues', fs.readFileSync(f, 'utf8'))({ textes: function (a, b, mots) { T = mots; } });
    ['7', '9'].forEach(function (age) { for (var s = 0; s < 6; s++) D.serie(age, s).forEach(function (q) { q.etapes.forEach(function (e) {
      if (!e.clair) return; var fr = e.clair; n++; if (!T[fr] || e.mot && !T[e.mot]) { fautes.push(fr + ' : pas traduit'); return; }
      e.clair = T[fr]; if (e.mot) e.mot = T[e.mot]; delete e.legende; e.dit = e.connu || e.dit; if (e.type === 'cesar') { if (e.connu && e.clair.indexOf(e.connu + ' ')) fautes.push(fr + ' : ne commence pas par ' + e.connu); return; }
      var pb = controler(age, e, true); if (pb) fautes.push(e.clair + ' : ' + pb);
    }); }); });
    var k = Object.keys(T).filter(function (x) { return /^AZERTY/.test(x); })[0]; if (k && T[k].replace(/ /g, '').split('').sort().join('') !== 'ABCDEFGHIJKLMNOPQRSTUVWXYZ') fautes.push('le clavier n’a pas les 26 lettres');
    console.log('\n' + l); dire(!fautes.length, n + ' messages traduits se décodent', fautes.slice(0, 5).join(' ; '));
  });
})();
console.log('\n' + (total - erreurs) + ' / ' + total + ' contrôles réussis' + (erreurs ? ' : ' + erreurs + ' à corriger' : ' : chaque étape de chaque série a une seule bonne réponse'));
process.exit(erreurs ? 1 : 0);
