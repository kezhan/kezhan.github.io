/* Which level for this age, in this country? An 11-year-old is at « collège » in France, still in primary school in Luxembourg and in China.
 * Cahier.niveau(age, 'F' | 'L' | 'C' | 'E') ; Cahier.habiller(document.body, age, country, subject). « adulte » is a choice (the button « Adulte » of the players' page), never guessed from an age: after 18, « universite ». */
(function (racine) {
  'use strict';
  var NIVEAUX = ['maternelle', 'primaire', 'college', 'lycee', 'universite', 'adulte'];
  /* the first age of each level; then what the level is called there */
  var PAYS = {
    F: { nom: 'France', debut: [3, 6, 11, 15, 18], dit: ['École maternelle', 'École élémentaire : CP, CE1, CE2, CM1, CM2', 'Collège : 6e, 5e, 4e, 3e', 'Lycée : 2de, 1re, terminale', 'Université'] },
    L: { nom: 'Luxembourg', debut: [3, 6, 12, 15, 19], dit: ['Cycle 1 (la première année est au choix)', 'Cycles 2, 3 et 4', 'Lycée : 7e, 6e, 5e', 'Lycée : 4e, 3e, 2e, 1re', 'Université'] },
    C: { nom: 'Chine', debut: [3, 6, 12, 15, 18], dit: ['Yòu’éryuán', 'Xiǎoxué, six ans', 'Chūzhōng, trois ans', 'Gāozhōng, trois ans', 'Dàxué'] },
    E: { nom: 'Angleterre', debut: [3, 5, 11, 16, 18], dit: ['Nursery, Reception', 'Primary school : Years 1 à 6', 'Secondary school : Years 7 à 11', 'Sixth form : Years 12 et 13', 'University'] }
  };
  function niveau(age, pays) { var d = (PAYS[pays] || PAYS.F).debut, k = 0, i; for (i = 0; i < d.length; i++) if (+age >= d[i]) k = i; return NIVEAUX[k]; }
  /* games give the age they know, 12 at most, and 'F': the player's file holds the true age and the country, if they were given (joueurs/joueurs.js) */
  function joueur(age) { var J = racine.Joueurs, j = null; try { j = J && J.vraiAge && J.actif(); } catch (e) { /* no memory: the page keeps what it was given */ } return j && +age === +j.age ? { age: J.vraiAge(j) >= J.ADULTE ? 'adulte' : J.vraiAge(j), pays: j.pays } : {}; }
  function habiller(el, age, pays, matiere) { var j = joueur(age); age = j.age || age; pays = j.pays || pays; el.classList.add('cahier'); el.dataset.niveau = NIVEAUX.indexOf(age) >= 0 ? age : niveau(age, pays); if (matiere) el.dataset.matiere = matiere; return el.dataset.niveau; }
  var C = { NIVEAUX: NIVEAUX, PAYS: PAYS, niveau: niveau, habiller: habiller };
  if (typeof module !== 'undefined' && module.exports) module.exports = C; else racine.Cahier = C;
})(typeof window !== 'undefined' ? window : global);
