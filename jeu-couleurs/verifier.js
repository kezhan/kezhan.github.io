// node verifier.js : vérifie que chaque défi est réalisable avec les pots proposés, que sa solution est la seule,
// et qu'un enfant daltonien peut la reconnaître à son nom. Sort avec le code 1 si un défi ne passe pas.
'use strict';
var C = require('./couleurs.js'), D = require('./grands.js');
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
console.log('Série difficile (codes, complémentaires, contrastes)');
var G = D.G, CRANS = [0, 51, 102, 153, 204, 255], TOUTES = [], vus9 = {};
CRANS.forEach(function (r) { CRANS.forEach(function (v) { CRANS.forEach(function (b) { TOUTES.push([r, v, b]); }); }); });
function memes(a, b) { return a.join() === b.join(); }
// la luminance, recalculée ici depuis la définition du web (WCAG), sans passer par grands.js
function luminance(c) { return [0.2126, 0.7152, 0.0722].reduce(function (s, p, i) { var v = c[i] / 255; return s + p * (v <= 0.03928 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4)); }, 0); }
function rapport(a, b) { var x = luminance(a), y = luminance(b); return (Math.max(x, y) + 0.05) / (Math.min(x, y) + 0.05); }
var PRIM = { 0: 'jaune', 4: 'rouge', 8: 'bleu' }, MELANGE = { 'bleu+rouge': 'violet', 'bleu+jaune': 'vert', 'jaune+rouge': 'orangé' };
D[9].forEach(function (d0, i0) { D.formes(d0).forEach(function (d, v) {
  var i = v ? (i0 + 1) + ' (variante ' + v + ')' : String(i0 + 1), ok = false, note = '', n;
  function dansLeTexte(c) { return d.dit.indexOf(c.join(', ')) >= 0; }
  if (G.molettes(d)) ok = d.cible.every(function (x) { return CRANS.indexOf(x) >= 0; });
  if (d.genre === 'suivre') { ok = ok && dansLeTexte(d.cible); note = d.cible.join(', ') + ' (' + C.nom(d.cible) + ')'; }
  else if (d.genre === 'hexa') { n = /#([0-9A-F]{2})([0-9A-F]{2})([0-9A-F]{2})/.exec(d.dit); ok = ok && !!n && memes([1, 2, 3].map(function (k) { return parseInt(n[k], 16); }), d.cible); note = (n && n[0]) + ' = ' + d.cible.join(', ');
    (d.su + ' ' + d.memo).replace(/([0-9A-F])\1, c’est (\d+) × 16 \+ (\d+) = (\d+)/g, function (t, s, a, b, r) { if (parseInt(s + s, 16) !== +r || a * 16 + +b !== +r) ok = false; }); }
  else if (d.genre === 'deviner') {
    var pres = 99; TOUTES.forEach(function (t) { if (!memes(t, d.cible)) pres = Math.min(pres, C.ecart(t, d.cible)); });
    ok = ok && pres > D.MARGE[7] && d.dit.indexOf(['le rouge', 'le vert', 'le bleu'][d.sait] + ' est à ' + d.cible[d.sait]) > 0 && d.su.indexOf(d.cible.join(', ')) > 0; note = d.teinte + ' ' + d.cible.join(', ') + ', autre code le plus proche à ' + pres.toFixed(1);
  } else if (d.genre === 'moitie') { ok = ok && dansLeTexte(d.base) && d.base.every(function (x, k) { return x === 2 * d.cible[k]; }); note = d.base.join(', ') + ' → ' + d.cible.join(', '); }
  else if (d.genre === 'negatif') { ok = ok && dansLeTexte(d.base) && d.base.every(function (x, k) { return x + d.cible[k] === 255; }); note = d.base.join(', ') + ' → ' + d.cible.join(', '); }
  else if (d.genre === 'blanc') {
    n = TOUTES.filter(function (t) { return t.every(function (x, k) { return x + d.base[k] === 255; }); });
    ok = ok && dansLeTexte(d.base) && n.length === 1 && memes(n[0], d.cible); note = d.base.join(', ') + ' + ' + d.cible.join(', ') + ' = blanc';
  } else if (d.genre === 'choix') { n = d.autres.concat([d.bon]).filter(function (c) { return C.nom(c).indexOf(d.quoi) === 0; }); ok = n.length === 1 && memes(n[0], d.bon) && d.autres.length === 3; note = d.quoi + ' : ' + d.bon.join(', ') + ' ; les autres : ' + d.autres.map(C.nom).join(', '); }
  else if (d.genre === 'cercle') {
    n = Object.keys(PRIM).filter(function (k) { return +k !== d.de; }).map(function (k) { return PRIM[k]; }).sort().join('+');
    ok = !!PRIM[d.de] && G.ROUE[d.de][0] === PRIM[d.de] && G.ROUE[G.face(d.de)][0] === MELANGE[n] && d.su.indexOf(MELANGE[n]) > 0; note = PRIM[d.de] + ' ↔ ' + G.ROUE[G.face(d.de)][0] + ' (' + n + ')';
  } else if (d.genre === 'fonds') {
    n = [[0, 1], [0, 2], [1, 2]].filter(function (p) { return d.gris[p[0]] === d.gris[p[1]]; }); ok = n.length === 1 && memes(n[0], d.bon) && Math.abs(d.fonds[d.bon[0]] - d.fonds[d.bon[1]]) > 150;
    var seul = [0, 1, 2].filter(function (k) { return d.bon.indexOf(k) < 0; })[0]; ok = ok && Math.abs(d.gris[seul] - d.gris[d.bon[0]]) >= 25; note = 'gris ' + d.gris.join(', ') + ' sur ' + d.fonds.join(', ');
  } else if (d.genre === 'panneaux') {
    n = d.liste.map(function (p) { return rapport(p[2], p[3]); }); ok = n.length === 4 && n.every(function (x, k) { return !k || n[k - 1] >= 1.5 * x; }) && n[3] < 2;
    ok = ok && d.liste.every(function (p, k) { return Math.abs(G.contraste(p[2], p[3]) - n[k]) < 0.02; }); note = d.liste.map(function (p, k) { return p[0] + ' sur ' + p[1] + ' ' + n[k].toFixed(1); }).join(' > ');
  }
  var ident = d.genre + JSON.stringify([d.cible, d.base, d.bon, d.de, d.gris, d.liste]); if (vus9[ident]) ok = false; vus9[ident] = 1;
  ok = ok && d.dit.length <= 150 && d.su.length <= 150 && [d.dit, d.su].every(function (t) { return /[.!?]$/.test(t) && !/\bans\b/.test(t); });
  dit(ok, i + '. ' + d.genre + ' : ' + note);
}); });
// les paliers doivent couvrir exactement chaque série, et la lumière ne se mélange pas à la peinture
[4, 7, 9].forEach(function (age) {
  var somme = 0, pur = true, debut = 0;
  (D.PALIERS[age] || []).forEach(function (n) {
    var bloc = D[age].slice(debut, debut + n);
    if (bloc.some(function (d) { return !!d.lumiere !== !!bloc[0].lumiere || d.aide !== bloc[0].aide || !!d.base !== !!bloc[0].base; })) pur = false;
    somme += n; debut += n;
  });
  dit(somme === D[age].length && pur, 'série ' + age + ' : ' + D.PALIERS[age].length + ' paliers pour ' + D[age].length + ' défis, chacun d’un seul genre');
});
console.log(soucis ? soucis + ' défi(s) à revoir' : 'Tous les défis sont réalisables.');
process.exit(soucis ? 1 : 0);
