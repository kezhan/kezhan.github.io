// node verifier.js : vérifie que chaque recette est réalisable avec les gestes offerts à l'enfant.
// Pour chaque étape, on explore tous les états atteignables (parcours en largeur sur Patisserie.coups)
// jusqu'à en trouver un que Patisserie.juge accepte. On contrôle aussi les graduations, les grammes ronds et les dessins.
'use strict';
var P = require('./recettes.js'), D = require('./dessins.js');
var erreurs = [], lignes = [];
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
  if (e.type === 'couper' && !D.formes[e.forme]) non(ou, 'forme inconnue : ' + e.forme);
}

[['4 ans', P.R4], ['7 ans', P.R7]].forEach(function (lot) {
  var ids = {};
  if (lot[1].length !== 10) non(lot[0], lot[1].length + ' recettes au lieu de 10');
  lignes.push('', lot[0]);
  lot[1].forEach(function (r, i) {
    if (ids[r.id]) non(lot[0], 'identifiant en double : ' + r.id); ids[r.id] = 1;
    if (!D.gateaux[r.dessin]) non(r.id, 'gâteau sans dessin : ' + r.dessin);
    var total = 0, detail = r.etapes.map(function (e, j) {
      var ou = lot[0] + ' / ' + r.id + ' / étape ' + (j + 1) + ' (' + e.type + ')';
      controler(ou, e, r);
      var s = plusCourt(e);
      if (!s) { non(ou, 'IMPOSSIBLE : aucun enchaînement de gestes ne mène à une réponse juste'); return e.type + ' ✗'; }
      if (P.juge(e, P.depart(e)).ok) non(ou, 'déjà juste sans rien faire');
      total += s.coups;
      // le texte de la consigne et des aides doit se construire sans trou
      [P.consigne(e), P.aide(e, 'trop', 1), P.aide(e, 'pas-assez', 2), P.aide(e, 'parts', 1), P.aide(e, 'parts', 2), P.aide(e, 'reste', 1), P.aide(e, 'inegal', 2)]
        .forEach(function (t) { if (!t || /undefined|NaN/.test(t)) non(ou, 'texte troué : ' + t); });
      return e.type + ' ' + s.coups;
    });
    lignes.push('  ' + String(i + 1).padStart(2) + '. ' + r.nom.padEnd(30) + String(total).padStart(3) + ' gestes au plus court   ' + detail.join(' · '));
  });
});

console.log(lignes.join('\n'));
if (erreurs.length) { console.log('\n' + erreurs.length + ' problème(s) :\n - ' + erreurs.join('\n - ')); process.exit(1); }
console.log('\nToutes les recettes sont réalisables.');
