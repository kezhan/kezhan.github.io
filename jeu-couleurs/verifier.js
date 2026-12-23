// node verifier.js : vérifie que chaque défi est réalisable avec les pots proposés, que sa solution est la seule,
// et qu'un enfant daltonien peut la reconnaître à son nom. Sort avec le code 1 si un défi ne passe pas.
'use strict';
var C = require('./couleurs.js'), D = require('./defis.js');
var soucis = 0;
function dit(ok, texte) { if (!ok) soucis++; console.log((ok ? '  ok   ' : '  ECHEC ') + texte); }
function ecrire(r) { return Object.keys(r).filter(function (k) { return r[k]; }).map(function (k) { return r[k] + ' ' + k; }).join(' + ') || 'vide'; }
function ajoute(a, b) { var r = {}, k; for (k in a) r[k] = a[k]; for (k in b) r[k] = (r[k] || 0) + b[k]; return r; }
// toutes les façons de verser exactement n gouttes prises dans pots
function tirages(pots, n) {
  if (!pots.length) return n ? [] : [{}];
  var out = [];
  for (var q = 0; q <= n; q++) tirages(pots.slice(1), n - q).forEach(function (r) { if (q) r[pots[0]] = q; out.push(r); });
  return out;
}
function proportionnelles(a, b) {
  var ka = Object.keys(a).filter(function (k) { return a[k]; }), kb = Object.keys(b).filter(function (k) { return b[k]; });
  if (ka.length !== kb.length) return false;
  var q = null;
  return ka.every(function (k) { if (!b[k]) return false; var x = a[k] / b[k]; if (q === null) q = x; return Math.abs(x - q) < 1e-9; });
}

console.log('4 ans');
D[4].forEach(function (d, i) {
  if (d.variantes) dit(false, (i + 1) + '. les variantes ne sont prévues (et vérifiées) qu’à 7 ans');
  var cible = C.peinture(d.cible), nomCible = C.nom(cible), bons = 0, pres = 99, memeNom = [];
  tirages(d.pots, d.gouttes).forEach(function (t) {
    var c = C.peinture(ajoute(d.base || {}, t)), e = C.ecart(c, cible);
    if (e < D.SEUIL) bons++; else { pres = Math.min(pres, e); if (C.nom(c) === nomCible) memeNom.push(ecrire(t)); }
  });
  var base = d.base ? C.nom(C.peinture(d.base)) : '';
  dit(bons === 1 && pres > D.MARGE[4] && !memeNom.length && base !== nomCible,
    (i + 1) + '. ' + (d.base ? ecrire(d.base) + ' (' + base + '), puis ' : '') + nomCible + ' ' + C.hex(cible) + ' : ' + bons + ' solution, autre mélange le plus proche à ' + pres.toFixed(1) +
    (memeNom.length ? ', MEME NOM pour ' + memeNom.join(' ; ') : ''));
});

console.log('7 ans');
var noms = {}, FEMININ = { vert: 'verte', bleu: 'bleue', noir: 'noire', blanc: 'blanche' };
D[7].forEach(function (d0, i0) { D.formes(d0).forEach(function (d, v) {
  var i = v ? (i0 + 1) + ' (variante ' + v + ')' : String(i0 + 1);
  if (d.lumiere) {
    var n = C.nomLumiere(d.lumiere), bonnes = 0, memes = 0, cible = C.lumiere(d.lumiere);
    for (var r = 0; r <= 2; r++) for (var v = 0; v <= 2; v++) for (var b = 0; b <= 2; b++) {
      if (d.niveaux === 2 && (r === 1 || v === 1 || b === 1)) continue;
      var e = { r: r, v: v, b: b }, pareil = r === d.lumiere.r && v === d.lumiere.v && b === d.lumiere.b;
      if (pareil) bonnes++; else if (C.nomLumiere(e) === n || C.ecart(C.lumiere(e), cible) < D.MARGE[7]) memes++;
    }
    var texte = i + '. lumière ' + n + ' ' + C.hex(cible) + ' : ' + bonnes + ' réglage, ' + memes + ' autre réglage du même nom ou trop proche';
    if (d.ombres) {
      var o = ['r', 'v', 'b'].filter(function (k) { return d.lumiere[k]; }).map(function (k) { var s = { r: d.lumiere.r, v: d.lumiere.v, b: d.lumiere.b }; s[k] = 0; return C.nomLumiere(s); });
      texte += ', ombres ' + o.map(function (x) { return FEMININ[x] || x; }).join(' et ');
    }
    dit(bonnes === 1 && !memes && (d.niveaux === 3 || [d.lumiere.r, d.lumiere.v, d.lumiere.b].indexOf(1) < 0), texte);
    return;
  }
  var cibleP = C.peinture(d.cible), ok = 0, intrus = [], presP = 99, total = 0, k;
  for (k in d.cible) total += d.cible[k];
  for (var n2 = 1; n2 <= d.max; n2++) tirages(d.pots, n2).forEach(function (t) {
    var e2 = C.ecart(C.peinture(t), cibleP);
    if (proportionnelles(t, d.cible)) { if (e2 < D.SEUIL) ok++; else intrus.push(ecrire(t)); }
    else { presP = Math.min(presP, e2); if (e2 < D.MARGE[7]) intrus.push(ecrire(t) + ' à ' + e2.toFixed(1)); }
  });
  var possible = Object.keys(d.cible).every(function (p) { return d.pots.indexOf(p) >= 0; }) && total === d.max;
  dit(possible && ok >= 1 && !intrus.length && !noms[d.teinte],
    i + '. ' + d.teinte + ' = ' + ecrire(d.cible) + ' ' + C.hex(cibleP) + ' (' + C.nom(cibleP) + ') : ' + ok + ' dosage(s) gagnant(s), autre recette la plus proche à ' + presP.toFixed(1) +
    (intrus.length ? ', INTRUS ' + intrus.join(' ; ') : ''));
  noms[d.teinte] = 1;
}); });
// les paliers doivent couvrir exactement chaque série, et la lumière ne se mélange pas à la peinture
[4, 7].forEach(function (age) {
  var somme = 0, pur = true, debut = 0;
  (D.PALIERS[age] || []).forEach(function (n) {
    var bloc = D[age].slice(debut, debut + n);
    if (bloc.some(function (d) { return !!d.lumiere !== !!bloc[0].lumiere || d.aide !== bloc[0].aide || !!d.base !== !!bloc[0].base; })) pur = false;
    somme += n; debut += n;
  });
  dit(somme === D[age].length && pur, age + ' ans : ' + D.PALIERS[age].length + ' paliers pour ' + D[age].length + ' défis, chacun d’un seul genre');
});
console.log(soucis ? soucis + ' défi(s) à revoir' : 'Tous les défis sont réalisables.');
process.exit(soucis ? 1 : 0);
