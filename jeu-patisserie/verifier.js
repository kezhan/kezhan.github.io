// node verifier.js : vérifie que chaque recette est réalisable avec les gestes offerts à l'enfant.
// Pour chaque étape, on explore tous les états atteignables (parcours en largeur sur Patisserie.coups)
// jusqu'à en trouver un que Patisserie.juge accepte. On contrôle aussi les graduations, les grammes ronds et les dessins.
// Chaque étape est essayée avec toutes ses variantes (Patisserie.variantes) : les nombres tirés au sort dans le jeu.
// On relit aussi ce qui est enseigné : doubles, moitiés, fractions, partages, et la ponctuation des phrases.
// (Le jeu lui-même se rejoue dans un navigateur avec node outils/jouer.js.)
'use strict';
var P = require('./recettes.js'), D = require('./dessins.js');
var erreurs = [], lignes = [], variantes = 0;
function non(ou, quoi) { erreurs.push(ou + ' : ' + quoi); }

function plusCourt(e) {
  var d = P.depart(e), vus = {}, file = [[d, 0]], k = JSON.stringify(d), tete = 0, n = 0;
  vus[k] = 1;
  while (tete < file.length) {
    var x = file[tete++]; n++;
    if (P.juge(e, x[0]).ok) return { coups: x[1], etats: n };
    P.coups(e, x[0]).forEach(function (s) { var c = JSON.stringify(s); if (!vus[c]) { vus[c] = 1; file.push([s, x[1] + 1]); } });
    if (n > 200000) break;
  }
  return null;
}

function controler(ou, e, r) {
  var c = P.cible(e);
  if (e.k) grande(ou, e, c);
  else if (e.base != null) {
    if (e.fois !== r.fois) non(ou, 'le facteur de l’étape (' + e.fois + ') n’est pas celui de la recette (' + r.fois + ')');
    if (c !== Math.round(c)) non(ou, 'la quantité à trouver n’est pas entière : ' + c);
  }
  if (e.type === 'verser') {
    if (c % e.pas) non(ou, c + ' mL ne tombe pas sur un pas de ' + e.pas);
    if (c % (e.repere / 2)) non(ou, c + ' mL ne tombe ni sur un trait chiffré ni au milieu de deux');
    if (e.repere % e.pas || e.max % e.repere) non(ou, 'graduations incohérentes');
    if (e.base != null && !e.k && e.base % (e.repere / 2)) non(ou, 'la quantité de la fiche est illisible sur le verre');
    if (!P.DE[e.quoi] || !D.ing[e.quoi]) non(ou, 'liquide inconnu : ' + e.quoi);
  }
  if (e.type === 'peser') {
    if (c % 10) non(ou, c + ' g n’est pas un nombre rond');
    if (!P.DE[e.quoi] || !D.ing[e.quoi]) non(ou, 'ingrédient inconnu : ' + e.quoi);
  }
  if (e.type === 'verser' || e.type === 'peser' || e.type === 'unites') { if (c <= 0 || c > e.max) non(ou, 'cible hors limites : ' + c); }
  if (e.type === 'unites' && !D.ing[e.quoi]) non(ou, 'dessin manquant : ' + e.quoi);
  if (e.type === 'suite') {
    e.ordre.concat(e.etal).forEach(function (g) { if (!D.ing[g] || !P.LE[g]) non(ou, 'ingrédient inconnu : ' + g); });
    if (new Set(e.etal).size !== e.etal.length) non(ou, 'un ingrédient est deux fois sur l’étal');
  }
  if (e.type === 'bocal') { if (e.a === e.b) non(ou, 'les deux bocaux sont pareils'); if (Math.max(e.a, e.b) > 9) non(ou, 'bocal trop plein'); }
  if (e.type === 'pile' || e.type === 'bocal' || e.type === 'partage') { if (!D.petit[e.quoi] || !P.DES[e.quoi]) non(ou, 'dessin ou nom manquant : ' + e.quoi); }
  if (e.type === 'partage' || (e.type === 'couper' && e.pourTous)) e.amis.forEach(function (a) { if (!D.amis[a]) non(ou, 'ami inconnu : ' + a); });
  if (e.type === 'partage' && e.n / e.amis.length > 4) non(ou, 'plus de 4 par assiette : illisible');
  if (e.type === 'couper' && !e.pourTous && !P.nomFraction(e)) non(ou, 'fraction sans nom : ' + e.num + '/' + e.den);
  if (e.type === 'couper' && (!D.formes[e.forme] || !P.FORME[e.forme])) non(ou, 'forme inconnue : ' + e.forme);
  // ce qui est enseigné
  if (e.base != null && !e.k) {
    if (e.fois !== 2 && e.fois !== 0.5) non(ou, 'ni double ni moitié : × ' + e.fois);
    if (e.fois === 2 && c !== e.base + e.base) non(ou, 'le double de ' + e.base + ' n’est pas ' + c);
    if (e.fois === 0.5 && c + c !== e.base) non(ou, 'la moitié de ' + e.base + ' n’est pas ' + c);
    if (r.pour * r.fois !== Math.round(r.pour * r.fois)) non(ou, 'nombre de personnes non entier');
  }
  if (e.type === 'peser') {             // atteignable avec les cuillères offertes, sans jamais dépasser la balance
    var reste = c; e.cuilleres.forEach(function (q) { reste -= Math.floor(reste / q) * q; });
    if (reste) non(ou, c + ' g ne se pèse pas avec les cuillères ' + e.cuilleres.join(', '));
  }
  if (e.type === 'partage' && e.n % e.amis.length) non(ou, e.n + ' ne se partage pas entre ' + e.amis.length);
  if (e.somme || e.reste) morceaux(ou, e);
  if (e.type === 'couper' && !e.pourTous) {
    if (e.num >= e.den || e.num < 1) non(ou, 'fraction hors de 0–1 : ' + e.num + '/' + e.den);
    if (e.fixe && (e.fixe * e.num) % e.den) non(ou, e.num + '/' + e.den + ' de ' + e.fixe + ' parts ne fait pas un nombre entier de parts');
    if (!e.fixe && e.den > e.partsMax) non(ou, 'impossible de couper en ' + e.den);
  }
  if (e.type === 'couper' && e.pourTous && e.amis.length > e.partsMax) non(ou, 'pas assez de parts pour tous');
  if (e.type === 'pile' && (e.modele < 1 || e.modele > e.max || (e.rel === 'plus' && e.modele >= e.max) || (e.rel === 'moins' && e.modele < 2))) non(ou, 'pile impossible : modèle ' + e.modele + ', max ' + e.max);
  if (e.type === 'bocal' && Math.min(e.a, e.b) < 1) non(ou, 'bocal vide');
}
// les grandes recettes : la quantité est recalculée à partir de la phrase dite à l'enfant, sans regarder les données
var EN = { kg: 1000, g: 1, L: 1000, dL: 100, cL: 10, mL: 1 }, MOTS = {}; Object.keys(P.FRACTION).forEach(function (f) { MOTS[P.FRACTION[f]] = +f.split('/')[0] / +f.split('/')[1]; });
var MOT = Object.keys(MOTS).sort(function (a, b) { return b.length - a.length; }).join('|');
function sans(t) { return t.replace(/<[^>]+>/g, '').replace(/\u202f/g, ''); }
function grande(ou, e, c) {
  var t = sans(P.consigne(e)), q = /([\d,]+)(?:\u00a0(kg|g|dL|cL|mL|L)| (?:œufs?|pommes?))/.exec(t), v, m;
  if (!q) return non(ou, 'pas de quantité dans la consigne : ' + t);
  v = +q[1].replace(',', '.') * (q[2] ? EN[q[2]] : 1);
  if ((m = /^Pour (\d+) personnes?.* pour (\d+) personnes?\.$/.exec(t))) v = v / m[1] * m[2];
  else if ((m = /(\d+)\u00a0% de (moins|plus)\.$/.exec(t))) v = v * (100 + (m[2] === 'plus' ? 1 : -1) * m[1]) / 100;
  else if ((m = new RegExp('seulement (' + MOT + ')\\.$').exec(t))) v = v * MOTS[m[1]];
  else if (!/la même quantité\.$/.test(t)) non(ou, 'consigne non reconnue : ' + t);
  if (Math.abs(v - c) > 1e-6) non(ou, 'la consigne donne ' + v + ', le jeu attend ' + c + ' : ' + t);
  if (c !== Math.round(c)) non(ou, 'quantité non entière : ' + c);
  if (sans(P.aide(e, 'trop', 2)).indexOf(String(c)) < 0) non(ou, 'la seconde aide ne donne pas la réponse');
}
function morceaux(ou, e) {
  var t = sans(P.consigne(e)), m, v;
  if ((m = new RegExp('donne-m’en (' + MOT + '), et encore (' + MOT + ')\\.$').exec(t))) v = MOTS[m[1]] + MOTS[m[2]];
  else if ((m = new RegExp('en garde (' + MOT + ')\\. Donne-moi tout le reste\\.$').exec(t))) v = 1 - MOTS[m[1]];
  else return non(ou, 'consigne non reconnue : ' + t);
  if (Math.abs(v - e.num / e.den) > 1e-9) non(ou, 'la consigne donne ' + v + ', le jeu attend ' + e.num + '/' + e.den);
}
// une phrase : pas de trou, une espace insécable devant « : ! ? ; », une majuscule au début, un point à la fin
function phrase(ou, t) {
  var nu = String(t).replace(/<[^>]+>/g, '');
  if (!t || /undefined|NaN|null/.test(t)) return non(ou, 'texte troué : ' + t);
  if (/[^\u00a0][:!?;]/.test(nu)) non(ou, 'espace insécable manquante devant la ponctuation : ' + nu);
  if (!/^[A-ZÀÉÈÊÎÔ0-9]/.test(nu)) non(ou, 'pas de majuscule : ' + nu);
  if (!/[.!?]$/.test(nu)) non(ou, 'pas de point final : ' + nu);
  if (/(?<![\wê])(de|le|la) (œ|[aeéèiouh])/i.test(nu.replace(/le (un|huit|onze|haut)/gi, '')) ) non(ou, 'élision manquante : ' + nu);
  if (/\b1 (parts|œufs|pommes|paquets)\b/.test(nu)) non(ou, 'pluriel après 1 : ' + nu);
}

// les proportions : pour chaque tirage possible, le liquide rapporté à la farine (mL pour 1 g) doit rester celui d'une vraie pâte
var PATE = { cookies: ['lait', 0.1, 0.4], crepes7: ['lait', 1.5, 2.7], tartepommes: ['eau', 0.15, 0.4], pancakes: ['lait', 0.9, 2.1], anniversaire7: ['lait', 0.3, 1.4], gaufres: ['lait', 0.6, 1.6], muffinsgrands: ['lait', 0.3, 1.1], eclairs: ['eau', 1.2, 1.8], cupcakesgrands: ['lait', 0.4, 1.3] };
function quantites(r, quoi) { var t = []; r.etapes.forEach(function (e) { if (e.quoi === quoi) P.variantes(e).forEach(function (v) { t.push(P.cible(v)); }); }); return t; }
P.R7.concat(P.GRANDES).forEach(function (r) {
  var q = PATE[r.id]; if (!q) return;
  quantites(r, 'farine').forEach(function (f) { quantites(r, q[0]).forEach(function (l) { if (l / f < q[1] || l / f > q[2]) non(r.id, 'pâte impossible : ' + f + ' g de farine pour ' + l + ' mL'); }); });
});
// la prudence : une phrase pour chaque recette, jamais de four pour ce qui cuit à la poêle, et chaque conseil est entendu à chaque âge
[P.R4, P.R7, P.GRANDES].forEach(function (liste) {
  var dits = liste.map(function (r, i) {
    var t = P.conseil(r, i); phrase('conseil / ' + r.id, t);
    if (/crêpe|pancake/i.test(r.nom) === /four/.test(t) && /four|poêle/.test(t)) non(r.id, 'mauvaise cuisson : ' + t);
    return t;
  });
  if (!dits.some(function (t) { return /four.*adulte/.test(t); }) || !dits.some(function (t) { return /mains/.test(t); }) || !dits.some(function (t) { return /couteau.*adulte/.test(t); })) non('conseils', 'four, mains ou couteau oubliés');
});

var TROIS = P.R4.map(function (r) { return P.recette(r, 3); });
TROIS.forEach(function (r) { if (r.etapes.length > 3 || r.etapes.some(function (e) { return (e.etal || e.amis || []).length > 3; })) non(r.id, 'trop de choix à trois ans'); });
if (P.recette(P.R4[0], 0) !== P.R4[0]) non('recette', 'sans joueur, la recette ne doit pas changer');
if (new Set(P.R7.concat(P.GRANDES).map(function (r) { return r.id; })).size !== 20) non('grandes', 'identifiant déjà pris');
[4, 7].forEach(function (a) { var t = P.AGES[a]; if (t.length !== (a === 4 ? 10 : 20) || t.some(function (x, i) { return i && x <= t[i - 1]; })) non('âges', 'les âges habituels ne montent pas'); });
[['4 ans', P.R4], ['7 ans', P.R7], ['3 ans', TROIS], ['grandes recettes', P.GRANDES]].forEach(function (lot) {
  var ids = {};
  if (lot[1].length !== 10) non(lot[0], lot[1].length + ' recettes au lieu de 10');
  lignes.push('', lot[0]);
  lot[1].forEach(function (r, i) {
    if (ids[r.id]) non(lot[0], 'identifiant en double : ' + r.id); ids[r.id] = 1;
    if (!D.gateaux[r.dessin]) non(r.id, 'gâteau sans dessin : ' + r.dessin);
    var total = 0, nvar = 0, detail = r.etapes.map(function (e0, j) {
      var ou0 = lot[0] + ' / ' + r.id + ' / étape ' + (j + 1) + ' (' + e0.type + ')', court = null, vs = P.variantes(e0);
      if (vs[0] !== e0) non(ou0, 'la première variante doit être l’étape elle-même');
      nvar += vs.length - 1;
      // le tirage au sort ne doit rien inventer : toujours une des variantes, étal et amis seulement mélangés
      for (var t = 0; t < 40; t++) {
        var x = P.varier(e0), cle = function (y) { var z = JSON.parse(JSON.stringify(y)); if (z.etal) z.etal.sort(); if (z.amis) z.amis = z.amis.length; return JSON.stringify(z); };
        if (!vs.some(function (y) { return cle(y) === cle(x); })) { non(ou0, 'tirage hors des variantes : ' + JSON.stringify(x)); break; }
        if (x.amis && (new Set(x.amis).size !== x.amis.length || x.amis.some(function (a) { return !D.amis[a]; }))) { non(ou0, 'amis tirés au sort incorrects : ' + x.amis); break; }
      }
      vs.forEach(function (e, n) {
        var ou = ou0 + (n ? ' variante ' + n + ' ' + JSON.stringify({ cible: e.cible, base: e.base, modele: e.modele, a: e.a, b: e.b }) : '');
        controler(ou, e, r);
        var s = plusCourt(e);
        if (!s) { non(ou, 'IMPOSSIBLE : aucun enchaînement de gestes ne mène à une réponse juste'); return; }
        if (P.juge(e, P.depart(e)).ok) non(ou, 'déjà juste sans rien faire');
        if (!n) court = s;
        // la consigne et toutes les aides possibles, relues une à une
        phrase(ou, P.consigne(e));
        ['trop', 'pas-assez', 'parts', 'reste', 'inegal', 'peu-de-parts', 'suite', 'compare'].forEach(function (ind) {
          [1, 2].forEach(function (niv) {
            phrase(ou, P.aide(e, ind, niv));
            if (e.type === 'couper' && !e.pourTous && !e.fixe) for (var p = e.den; p <= e.partsMax; p += e.den) phrase(ou, P.aide(e, ind, niv, { parts: p, a: [0] }));
          });
        });
      });
      if (!court) return e0.type + ' ✗';
      total += court.coups;
      return e0.type + ' ' + court.coups;
    });
    // le quatre-quarts : le même poids de chaque ingrédient pesé
    if (r.id === 'quatrequarts') { var poids = r.etapes.filter(function (e) { return e.type === 'peser'; }).map(P.cible); if (new Set(poids).size !== 1) non(r.id, 'un quatre-quarts a le même poids de chaque ingrédient : ' + poids); }
    variantes += nvar;
    lignes.push('  ' + String(i + 1).padStart(2) + '. ' + r.nom.padEnd(30) + String(total).padStart(3) + ' gestes au plus court   ' + detail.join(' · '));
  });
});

console.log(lignes.join('\n'));
if (erreurs.length) { console.log('\n' + erreurs.length + ' problème(s) :\n - ' + erreurs.join('\n - ')); process.exit(1); }
console.log('\nToutes les recettes sont réalisables, avec leurs ' + variantes + ' variantes ; calculs et phrases relus.');
