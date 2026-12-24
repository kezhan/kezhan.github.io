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
  if (e.base != null) {
    if (e.fois !== r.fois) non(ou, 'le facteur de l’étape (' + e.fois + ') n’est pas celui de la recette (' + r.fois + ')');
    if (c !== Math.round(c)) non(ou, 'la quantité à trouver n’est pas entière : ' + c);
  }
  if (e.type === 'verser') {
    if (c % e.pas) non(ou, c + ' mL ne tombe pas sur un pas de ' + e.pas);
    if (c % (e.repere / 2)) non(ou, c + ' mL ne tombe ni sur un trait chiffré ni au milieu de deux');
    if (e.repere % e.pas || e.max % e.repere) non(ou, 'graduations incohérentes');
    if (e.base != null && e.base % (e.repere / 2)) non(ou, 'la quantité de la fiche est illisible sur le verre');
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
  if (e.base != null) {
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
  if (e.type === 'couper' && !e.pourTous) {
    if (e.num >= e.den || e.num < 1) non(ou, 'fraction hors de 0–1 : ' + e.num + '/' + e.den);
    if (e.fixe && (e.fixe * e.num) % e.den) non(ou, e.num + '/' + e.den + ' de ' + e.fixe + ' parts ne fait pas un nombre entier de parts');
    if (!e.fixe && e.den > e.partsMax) non(ou, 'impossible de couper en ' + e.den);
  }
  if (e.type === 'couper' && e.pourTous && e.amis.length > e.partsMax) non(ou, 'pas assez de parts pour tous');
  if (e.type === 'pile' && (e.modele < 1 || e.modele > e.max || (e.rel === 'plus' && e.modele >= e.max) || (e.rel === 'moins' && e.modele < 2))) non(ou, 'pile impossible : modèle ' + e.modele + ', max ' + e.max);
  if (e.type === 'bocal' && Math.min(e.a, e.b) < 1) non(ou, 'bocal vide');
}
// une phrase : pas de trou, une espace insécable devant « : ! ? ; », une majuscule au début, un point à la fin
function phrase(ou, t) {
  var nu = String(t).replace(/<[^>]+>/g, '');
  if (!t || /undefined|NaN|null/.test(t)) return non(ou, 'texte troué : ' + t);
  if (/[^\u00a0][:!?;]/.test(nu)) non(ou, 'espace insécable manquante devant la ponctuation : ' + nu);
  if (!/^[A-ZÀÉÈÊÎÔ]/.test(nu)) non(ou, 'pas de majuscule : ' + nu);
  if (!/[.!?]$/.test(nu)) non(ou, 'pas de point final : ' + nu);
  if (/(?<![\wê])(de|le|la) (œ|[aeéèiouh])/i.test(nu.replace(/le (un|huit|onze|haut)/gi, '')) ) non(ou, 'élision manquante : ' + nu);
  if (/\b1 (parts|œufs|pommes|paquets)\b/.test(nu)) non(ou, 'pluriel après 1 : ' + nu);
}

// les proportions : pour chaque tirage possible, le liquide rapporté à la farine (mL pour 1 g) doit rester celui d'une vraie pâte
var PATE = { cookies: ['lait', 0.1, 0.4], crepes7: ['lait', 1.5, 2.7], tartepommes: ['eau', 0.15, 0.4], pancakes: ['lait', 0.9, 2.1], anniversaire7: ['lait', 0.3, 1.4] };
function quantites(r, quoi) { var t = []; r.etapes.forEach(function (e) { if (e.quoi === quoi) P.variantes(e).forEach(function (v) { t.push(P.cible(v)); }); }); return t; }
P.R7.forEach(function (r) {
  var q = PATE[r.id]; if (!q) return;
  quantites(r, 'farine').forEach(function (f) { quantites(r, q[0]).forEach(function (l) { if (l / f < q[1] || l / f > q[2]) non(r.id, 'pâte impossible : ' + f + ' g de farine pour ' + l + ' mL'); }); });
});
// la prudence : une phrase pour chaque recette, jamais de four pour ce qui cuit à la poêle, et chaque conseil est entendu à chaque âge
[P.R4, P.R7].forEach(function (liste) {
  var dits = liste.map(function (r, i) {
    var t = P.conseil(r, i); phrase('conseil / ' + r.id, t);
    if (/crêpe|pancake/i.test(r.nom) === /four/.test(t) && /four|poêle/.test(t)) non(r.id, 'mauvaise cuisson : ' + t);
    return t;
  });
  if (!dits.some(function (t) { return /four.*adulte/.test(t); }) || !dits.some(function (t) { return /mains/.test(t); }) || !dits.some(function (t) { return /couteau.*adulte/.test(t); })) non('conseils', 'four, mains ou couteau oubliés');
});

[['4 ans', P.R4], ['7 ans', P.R7]].forEach(function (lot) {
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
