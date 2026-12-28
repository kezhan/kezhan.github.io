/* Tout ce que le cahier contient. Ajouter une classe : un fichier dans programmes/, et son nom ici. Ajouter un pays : un fichier dans pays/, et son nom ici. Rien d'autre à toucher.
 *   programmes/ : ce qui existe vraiment et se joue ; l'identifiant dit le pays et la classe (« fr-cp-maths » : pays/fr.js, classe « cp »). La matière y est écrite aussi ; les maths restent en premier.
 *   pays/ : le nom, le drapeau, les classes et l'âge à la rentrée. Un pays sans programme n'est jamais proposé à l'enfant ; le parent le voit, marqué « pas encore ».
 *   exos : les exercices, chargés seulement là où l'on joue (<script src="liste.js" data-exos>). */
(function () {
  'use strict';
  var L = {
    pays: ['fr', 'lu', 'gb', 'cn'],
    programmes: ['fr-ps-maths', 'fr-ps-francais', 'fr-ms-maths', 'fr-ms-francais', 'fr-gs-maths', 'fr-gs-francais', 'fr-cp-maths', 'fr-ce1-maths', 'fr-ce2-maths', 'fr-cm1-maths', 'fr-cm2-maths', 'fr-cp-francais', 'fr-ce1-francais', 'fr-ce2-francais', 'fr-cm1-francais', 'fr-cm2-francais',
      'fr-cp-sciences', 'fr-ce1-sciences', 'fr-ce2-sciences', 'fr-cm1-sciences', 'fr-cm2-sciences',
      'fr-cp-histgeo', 'fr-ce1-histgeo', 'fr-ce2-histgeo', 'fr-cm1-histgeo', 'fr-cm2-histgeo'],
    exos: ['exos', 'exos-ce1', 'exos-ce2', 'exos-gs', 'gestes', 'gestes-cm1', 'gestes-cm2', 'a-la-main', 'exos-cm1', 'exos-cm2', 'images-fr', 'mots-fr', 'exos-fr', 'mots-fr-ce1', 'exos-fr-ce1', 'mots-fr-ce2', 'exos-fr-ce2', 'gestes-fr', 'gestes-fr-ce2', 'mots-fr-cm1', 'exos-fr-cm1', 'mots-fr-cm2', 'exos-fr-cm2', 'gestes-fr-cm1', 'dessins-sci', 'planches-sci', 'gestes-sci', 'exos-sci', 'exos-sci3', 'cartes-hg', 'planches-hg', 'exos-hg', 'exos-hg2', 'dessins-mat', 'gestes-mat', 'exos-mat', '../jeu-lettres/lettres', 'dessins-lg', 'exos-lg']
  };
  if (typeof module === 'object' && module.exports) { module.exports = L; return; }
  var moi = document.currentScript, ici = moi.getAttribute('src').replace(/[^\/]*$/, '');
  function charger(f) { document.write('<script src="' + ici + f + '.js"><\/script>'); }
  L.pays.forEach(function (x) { charger('pays/' + x); }); L.programmes.forEach(function (x) { charger('programmes/' + x); });
  if (moi.hasAttribute('data-exos')) L.exos.forEach(charger);
})();
