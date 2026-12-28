/* Les films de la salle de tous les jours, en deux lignes chacun, pour le grand réseau (univers/) : il ne charge pas les films eux-mêmes. Les titres sont vérifiés contre films/*.js par verifier.js.
 * nom, dom (domaine de joueurs/liens.js), niv, texte [court, long]. */
(function (racine) {
  'use strict';
  var L = [
    { id: 'bateau', nom: 'Le bateau de fer', dom: 4, niv: 3, texte: ['La boule coule, la coque flotte. C’est la même pâte !', 'La même pâte coule en boule et flotte en coque : une coque pousse beaucoup plus d’eau. Tant que l’eau poussée pèse autant que le bateau, il flotte.'] },
    { id: 'lune', nom: 'La Lune qui change', dom: 7, niv: 3, texte: ['Une moitié de la Lune est toujours au soleil. On ne la voit pas toujours en entier.', 'Le Soleil éclaire toujours une moitié de la Lune. En tournant autour de nous, elle nous la montre plus ou moins : ce n’est pas l’ombre de la Terre.'] },
    { id: 'arc', nom: 'L’arc-en-ciel', dom: 4, niv: 3, texte: ['Le Soleil dans ton dos, la pluie devant toi : voilà l’arc.', 'Chaque goutte plie la lumière, la renvoie et sépare ses couleurs. Le rouge revient à 42 degrés environ, le violet à 40 : l’arc suit ton œil, on ne l’atteint jamais.'] },
    { id: 'boeuf', nom: 'Le bœuf dans le A', dom: 3, niv: 3, texte: ['Retourne un A : voilà deux cornes et un museau !', 'Il y a plus de trois mille ans, une tête de bœuf notait un son. Couchée par les Phéniciens, tournée encore par les Grecs, elle est devenue notre A.'] },
    { id: 'hanzi', nom: 'Le Soleil au pinceau', dom: 3, niv: 3, texte: ['Trace le Soleil, la montagne et l’arbre, comme en Chine.', 'Quelques caractères chinois viennent d’un dessin. Mais la plupart mêlent un sens et un son, comme celui de maman : une femme, et un cheval qui se dit « ma ».'] },
    { id: 'enclos', nom: 'Les deux enclos', dom: 2, niv: 3, texte: ['La même clôture, et pas la même herbe !', 'Avec 24 mètres de clôture, un enclos long et fin a peu d’herbe, un carré en a 36 carrés. Le tour et l’aire sont deux mesures différentes.'] }
  ];
  var O = { L: L }; if (typeof module === 'object' && module.exports) module.exports = O; racine.FilmsJours = O;
})(typeof window === 'object' ? window : this);
