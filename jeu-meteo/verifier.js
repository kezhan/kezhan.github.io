// node verifier.js : relit missions.js et vérifie que chaque manche est jouable (une bonne réponse parmi les choix,
// une aide pour chaque mauvaise réponse, une explication à la fin). Sort avec un code d'erreur au moindre écart.
'use strict';
var M = require('./missions.js'), erreurs = 0;
function dire(ok, texte) { if (!ok) { erreurs++; console.log(' RATÉ ' + texte); } }
[4, 7].forEach(function (age) {
  dire(M[age].length >= 8, age + ' ans : au moins 8 missions');
  M[age].forEach(function (mi, i) {
    dire(mi.titre && mi.icone && mi.manches.length >= 3, age + ' ans, mission ' + (i + 1) + ' : titre, icône et au moins 3 manches');
    mi.manches.forEach(function (m, k) {
      var ou = age + ' ans, mission ' + (i + 1) + ', manche ' + (k + 1) + ' (' + m.type + ')';
      dire(!!m.q, ou + ' : une consigne');
      dire(m.type === 'info' || m.type === 'cycle' || !!m.savoir, ou + ' : une explication');
      if (m.type === 'choix') { dire(m.options.indexOf(m.bon) >= 0, ou + ' : la bonne réponse est proposée'); m.options.forEach(function (o) { dire(o === m.bon || !!((m.aides && m.aides[o]) || m.aide), ou + ' : une aide pour « ' + o + ' »'); }); }
      if (m.type === 'multi') { dire(m.bons.every(function (b) { return m.options.indexOf(b) >= 0; }) && m.bons.length < m.options.length, ou + ' : les bonnes réponses sont proposées, avec des intrus'); m.options.forEach(function (o) { dire(m.bons.indexOf(o) >= 0 || !!((m.aides && m.aides[o]) || m.aide), ou + ' : une aide pour « ' + o + ' »'); }); }
      if (m.type === 'regle') dire(m.cible >= -20 && m.cible <= 40 && m.cible !== m.tab.v && !!m.aide, ou + ' : cible atteignable');
      if (m.type === 'ordre') dire(m.ordre.slice().sort().join() === m.options.slice().sort().join() && m.ordre.join() !== m.options.join(), ou + ' : mêmes étiquettes, mélangées');
      if (m.type === 'orbite') dire(['printemps', 'ete', 'automne', 'hiver'].indexOf(m.bon) >= 0 && !!m.aide, ou + ' : une saison à trouver');
      if (m.type === 'carte') Object.keys(m.bulletin).forEach(function (z) { dire(['nord', 'sud', 'est', 'ouest', 'centre'].indexOf(z) >= 0 && m.palette.indexOf(m.bulletin[z]) >= 0, ou + ' : ' + z + ' = ' + m.bulletin[z]); });
    });
  });
  console.log(age + ' ans : ' + M[age].length + ' missions, ' + M[age].reduce(function (n, mi) { return n + mi.manches.length; }, 0) + ' manches');
});
dire(M.CYCLE.length === 5, 'le cycle de l’eau a cinq étapes');
console.log(erreurs ? erreurs + ' problème(s)' : 'Tout est jouable.');
process.exit(erreurs ? 1 : 0);
