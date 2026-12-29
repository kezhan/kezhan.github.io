/* What is behind each door: what one does there, and its games [folder, title as in ../jeux.js, the age it suits best].
 * At most four are shown, the closest to the player's age first. outils/verifier.js compares this list with the games of the site. */
(function (R) {
  'use strict';
  var P = {
    ecole: { dit: 'Ici, on apprend à lire et à compter.', jeux: [['jeu-lettres', "L'école des lettres", 4], ['jeu-ecriture', "Mon cahier d'écriture", 6], ['jeu-lecture', 'La fabrique des syllabes', 6], ['jeu-calcul', 'La course des dragons', 7], ['jeu-tables', "L'école des petits sorciers", 8], ['jeu-orthographe', 'La chasse aux mots', 9]] },
    mairie: { dit: 'Ici, on décide ensemble pour tout le village.', jeux: [['jeu-calendrier', 'La ronde du temps', 5], ['jeu-horloge', "L'horloge du réveillon", 7], ['jeu-village', 'Le village qui décide', 8]] },
    boulangerie: { dit: 'Ici, on vend le pain et les gâteaux.', jeux: [['jeu-patisserie', 'La petite pâtisserie', 6]] },
    pizzeria: { dit: 'Ici, on coupe les pizzas en parts.', jeux: [['jeu-fractions', 'La pizzeria des fractions', 7]] },
    poste: { dit: 'Ici, on envoie les lettres.', jeux: [['jeu-poste', 'La poste des petits facteurs', 5]] },
    docteur: { dit: 'Ici, on soigne les gens.', jeux: [['jeu-sante', 'Les petits docteurs', 5], ['jeu-corps', 'Mon corps, quelle machine !', 6], ['jeu-3d-corps', 'Le voyage dans le corps', 8]] },
    epicerie: { dit: 'Ici, on achète des fruits et des légumes.', jeux: [['jeu-monnaie', 'La tirelire et la petite épicerie', 6]] },
    pompiers: { dit: 'Ici, le camion rouge est toujours prêt.', jeux: [['jeu-pompiers', 'La caserne des pompiers', 5]] },
    chantier: { dit: 'Ici, on construit une maison.', jeux: [['jeu-3d-chantier', 'Le grand chantier en 3D', 6], ['jeu-ponts', 'Les bâtisseurs de ponts', 8]] },
    gare: { dit: 'Ici, on prend le train.', jeux: [['jeu-train', 'Le petit train des nombres', 4], ['jeu-metro', 'Le métro des explorateurs', 7]] },
    maison: { dit: 'Ici, on habite.', jeux: [['jeu-emotions', 'Le pays des émotions', 4], ['jeu-cuisine', 'Les petits chefs du monde', 6], ['jeu-maison', 'La maison des grands', 7]] },
    moulin: { dit: 'Ici, la rivière fait tourner la roue.', jeux: [['jeu-engrenages', "L'atelier des engrenages", 7]] },
    grange: { dit: 'Ici vivent les animaux.', jeux: [['jeu-ferme', 'La ferme des quatre saisons', 4], ['jeu-potager', 'Le potager des saisons', 6], ['jeu-plante', 'Ma plante à moi', 7]] },
    carrefour: { dit: 'Ici, on regarde bien avant de traverser.', jeux: [['jeu-route', "Le chemin de l'école", 5]] },
    champ: { dit: 'Ici pousse le blé.', jeux: [] },
    fournil: { dit: 'Ici, le boulanger fait le pain.', jeux: [] }
  };
  function choisir(id, age) { var a = age || 6; return P[id].jeux.slice().sort(function (x, y) { return Math.abs(x[2] - a) - Math.abs(y[2] - a) || x[2] - y[2]; }).slice(0, a < 6 ? 3 : 4); }
  function jeu(d) { var r = null; Object.keys(P).forEach(function (k) { P[k].jeux.forEach(function (j) { if (j[0] === d) r = j; }); }); return r; }
  var S = { lieux: P, choisir: choisir, jeu: jeu }; if (typeof module !== 'undefined' && module.exports) module.exports = S; else R.PORTES = S;
})(typeof window === 'undefined' ? this : window);
