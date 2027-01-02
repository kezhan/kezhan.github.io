/* Les détectives de la forêt : les six étapes (l'étoile pour la maternelle, puis une par année de primaire), et six enquêtes où l'on agit (gestes.js).
 * La sauvegarde retient la série (4, 7, 9) et le nom de l'enquête : on ajoute des noms, on n'en change jamais un seul.
 * Étoile et étape 1 : série 4. Étapes 2 et 3 : série 7. Étapes 4 et 5 : série 9. */
(function () {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, F = noeud ? require('./donnees.js') : window.Foret;
  if (noeud && !F.ENQUETES['9']) F.ENQUETES['9'] = require('./grands.js').ENQUETES.slice();
  var NEUVES = {
    '4': [
      { id: 'lit-herisson', saison: 'automne', animal: 'herisson', geste: 'lit', feuilles: 6, bravo: 'Le hérisson a dormi tout l’hiver dans son lit de feuilles.' },
      { id: 'cachettes', saison: 'automne', animal: 'ecureuil', geste: 'cachettes', bravo: 'L’écureuil cache ses noisettes une par une. Celles qu’il oublie peuvent devenir des arbres !' }],
    '7': [
      { id: 'suivre', saison: 'hiver', animal: 'renard', geste: 'suivre', titre: 'Suivre une piste', bravo: 'Bravo ! Un bon pisteur vérifie chaque trace avant d’avancer. La neige raconte tout ce qui s’est passé la nuit.' },
      { id: 'carre', saison: 'ete', animal: 'herisson', geste: 'carre', titre: 'Un mètre carré', bravo: 'Bravo ! Le sol de la forêt est plein de petites bêtes. Le hérisson, lui, vient les manger la nuit.' }],
    '9': [
      { id: 'pelote', saison: 'hiver', animal: 'chouette', geste: 'pelote', titre: 'La pelote de la chouette', bravo: 'Bravo ! La chouette avale ses proies entières, puis recrache les os et les poils. Une vraie pelote se touche avec des gants, et avec un adulte.' },
      { id: 'hauteur', saison: 'ete', animal: 'ecureuil', geste: 'hauteur', titre: 'La hauteur d’un arbre', bravo: 'Bravo ! Avec un bâton ou une ombre, on mesure un arbre sans grimper. Pour aller tout en haut, il faut être un écureuil.' }]
  };
  // l'ordre de chaque étape suit celui des saisons
  var ETAPES = [
    { serie: '4', l: ['lapin', 'pic', 'lit-herisson', 'ecureuil', 'chevreuil'], conseil: 'printemps' },
    { serie: '4', l: ['mesange', 'grenouille', 'renard', 'herisson', 'chouette', 'cachettes', 'blaireau'], conseil: 'automne' },
    { serie: '7', l: ['chaine-mesange', 'blaireau', 'chaine-renard', 'sanglier', 'chaine-chouette', 'lapin', 'suivre'], conseil: 'hiver' },
    { serie: '7', l: ['cerf', 'carre', 'ecureuil', 'hiver-arrive', 'vrai-sommeil'], conseil: 'ete' },
    { serie: '9', l: ['cle-arbres', 'cernes-ete', 'mesure-ete', 'cle-animaux', 'pelote'], conseil: 'printemps' },
    { serie: '9', l: ['reseau-printemps', 'hauteur', 'reseau-automne', 'cernes-hiver', 'mesure-hiver'], conseil: 'ete' }
  ];
  Object.keys(NEUVES).forEach(function (s) { NEUVES[s].forEach(function (q) { q.type = 'geste'; if (!F.ENQUETES[s].some(function (z) { return z.id === q.id; })) F.ENQUETES[s].push(q); }); });
  ETAPES.forEach(function (e) { e.enquetes = e.l.map(function (id) { return F.ENQUETES[e.serie].filter(function (q) { return q.id === id; })[0]; }); });
  F.ETAPES = ETAPES;
  if (noeud) module.exports = F;
})();
