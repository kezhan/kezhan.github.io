/* Les vraies images : ce qu'elles montrent, leur auteur et leur licence (lues sur la page du fichier, sur Wikimedia Commons). La liste avec les adresses est dans images/CREDITS.md.
 * Une étape dont l'image manque saute sa question sur l'image : le jeu marche sans. */
(function (R) {
  'use strict';
  var I = {};
  if (typeof module !== 'undefined' && module.exports) module.exports = I; else R.Images = I;
})(typeof window !== 'undefined' ? window : this);
