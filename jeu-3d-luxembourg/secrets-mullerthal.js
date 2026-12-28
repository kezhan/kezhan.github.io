/* Le Mullerthal : les mesures, les couches de la pierre, la meule tirée du rocher, l'eau qui remplit un seau, et les textes. Aucun dessin ici.
 * Les mesures et leurs sources : outils-jeux/sources.md. verifier.js refait chaque réponse. */
(function (racine) {
  'use strict';
  var S = { LONG: 150, LARGE: 10, HAUT: 45 };
  // la fente : les couches se suivent quand le rocher de droite est à la bonne hauteur (un cran = 8 centimètres)
  S.CRAN = .08; S.JUSTE = -3; S.DEPART = 5; S.accord = function (v) { return Math.sign(v - S.JUSTE); };
  // la meule : dans quel ordre travailler
  S.ORDRE = ['cercle', 'creuser', 'bois', 'eau'];
  // les trois filets, en litres par seconde, et un seau de 12 litres
  S.SEAU = 12; S.FILETS = [2, 4, 3]; S.temps = function (i) { return S.SEAU / S.FILETS[i]; };

  S.LISTE = [
    { id: 'couche', lieu: 'La fente', nom: 'Le secret des couches', signe: 'Deux rochers rayés, et une fente au milieu. Est-ce que c’était un seul rocher ?', bouton: 'Regarder les rayures', formule: 'mêmes couches, même ordre = un seul rocher autrefois', sert: 'Les géologues suivent une couche d’un bord à l’autre d’une vallée. Ils devinent ainsi ce qui a bougé.', vrai: 'Fais trois couches de pâte à modeler. Coupe avec un grand, puis écarte : les couches se suivent encore.',
      niveaux: [
        { q: 'Monte ou descends le rocher de droite, jusqu’à ce que les couches se suivent.', aide: 'Regarde la couche rouge : elle doit passer tout droit d’un rocher à l’autre.',
          histoire: 'C’était un seul rocher ! Dessous, il y a une couche molle qui garde l’eau. Les gros blocs ont glissé dessus, tout doucement, et une fente s’est ouverte.' },
        { q: 'Imagine une fente qui s’ouvre de 1 millimètre par an. Combien d’années faut-il pour qu’elle mesure 1 mètre ?', bon: 1000, unite: 'années', dessin: 1, formule: 'temps = distance ÷ vitesse', sert: 'Un ongle, un arbre, une montagne : ce qui bouge très lentement finit par aller loin.', vrai: 'Fais une marque sur un ongle avec un feutre. Regarde-la chaque dimanche : elle avance !',
          aide: 'Dans 1 mètre, il y a 100 centimètres. Et dans 1 centimètre, il y a 10 millimètres.',
          histoire: 'Personne ne peut le voir bouger. Pourtant, avec beaucoup de temps, on peut passer entre les deux rochers.' },
        { q: 'La paroi fait 45 mètres de haut. Imagine des couches de 3 mètres, posées l’une sur l’autre. Combien y en a-t-il ?', bon: 15, unite: 'couches', dessin: 2, formule: 'nombre de couches = hauteur ÷ épaisseur', sert: 'Compter les couches, c’est lire le temps : la plus basse est la plus vieille.', vrai: 'Empile tes livres un par un. Lequel as-tu posé en premier ? C’est pareil pour les rochers.',
          aide: '10 couches font 30 mètres. Il reste 15 mètres : encore combien de couches de 3 ?',
          histoire: 'Cette pierre, c’est du sable tombé au fond d’une mer, couche après couche. Bien plus tard, le fond de la mer s’est soulevé. Tu marches dedans !' }] },
    { id: 'meule', lieu: 'La carrière', nom: 'Le secret de la meule', signe: 'Des ronds dans le rocher ! Qui a pris ces grandes pierres rondes, et comment ?', bouton: 'Tailler une meule', formule: 'le bois mouillé gonfle, et il pousse très fort', sert: 'Une porte en bois ferme mal quand il pleut beaucoup : le bois a gonflé.', vrai: 'Mets des haricots secs dans un verre, et de l’eau. Regarde le lendemain : ils ont gonflé comme le bois.',
      niveaux: [
        { q: 'Une meule sert à écraser le blé. Dans quel ordre faut-il travailler pour la sortir du rocher ?', aide: 'D’abord on dessine. L’eau vient en tout dernier.',
          histoire: 'L’eau gonfle le bois, le bois pousse, et la pierre se décolle toute seule ! Les ronds de la Hohllay sont la trace des meules parties au moulin.' },
        { q: 'On dessine le cercle avec un clou et une ficelle. La meule doit mesurer 120 centimètres de large. Quelle longueur de ficelle ?', bon: 60, unite: 'cm', dessin: 1, formule: 'rayon = largeur du cercle ÷ 2', sert: 'Pour un parterre de fleurs ou une piste de cirque, un piquet et une corde suffisent.', vrai: 'Avec un grand, trace un cercle dehors : un bâton au milieu, une ficelle et une craie.',
          aide: 'La ficelle va du milieu jusqu’au bord. C’est la moitié de la largeur.',
          histoire: 'La ficelle, c’est le rayon. Tous les points du cercle sont à la même distance du clou : voilà pourquoi il est si rond.' },
        { q: 'Le tour d’un cercle mesure un peu plus de 3 fois sa largeur. La meule fait 120 centimètres de large. Compte avec 3 : combien pour le tour ?', bon: 360, unite: 'cm', dessin: 2, formule: 'le tour ≈ 3,14 × la largeur', sert: 'On sait ainsi combien de ruban acheter pour un gâteau rond, ou combien une roue avance en un tour.', vrai: 'Entoure une assiette avec une ficelle. Ta ficelle fait trois assiettes de large, et encore un petit bout.',
          aide: 'Compte 3 fois 120 : 120, 240, puis encore 120.',
          histoire: 'Le petit bout en plus a rendu célèbre un nombre qui ne finit jamais : pi, environ 3,14. Avec lui, le vrai tour fait presque 377 centimètres.' }] },
    { id: 'eau', lieu: 'La cascade', nom: 'Le secret du seau', signe: 'Trois filets d’eau sous un petit pont. Lequel donne le plus d’eau ?', bouton: 'Prendre le seau', formule: 'débit = litres ÷ secondes', sert: 'On choisit ainsi une douche qui gaspille moins, ou une pompe pour les pompiers.', vrai: 'Avec un grand, compte les secondes pour remplir une bouteille au robinet. Garde l’eau pour les plantes !',
      niveaux: [
        { q: 'Mets le même seau sous chaque filet, et compte les secondes.', suite: 'Le filet le plus fort est celui qui remplit le seau en combien de secondes ?', choix: [6, 3, 4], bon: 3, unite: 'secondes', aide: 'Le filet le plus fort va le plus vite. Alors il lui faut moins de temps, pas plus !',
          histoire: 'Plus le filet est fort, moins il faut de temps. Un grand nombre ne veut pas toujours dire « plus » : ici, c’est le contraire !' },
        { q: 'Le seau contient 12 litres. Le filet du milieu le remplit en 3 secondes. Combien de litres donne-t-il en 1 seconde ?', bon: 4, unite: 'litres', dessin: 1,
          aide: 'Partage les 12 litres en 3 secondes, pareil pour chaque seconde.',
          histoire: 'Cela s’appelle le débit. On mesure ainsi un robinet, une rivière, et même le sang que ton cœur envoie.' },
        { q: 'Les trois filets donnent 2, 4 et 3 litres par seconde. Combien de litres tombent ensemble en 1 minute ?', bon: 540, unite: 'litres', dessin: 2, formule: 'litres = débit × temps', vrai: 'Cherche le compteur d’eau de la maison avec un grand. Regarde ce qui tourne quand un robinet coule.',
          aide: 'D’abord ensemble : 2 + 4 + 3 = 9 litres par seconde. Puis 60 secondes : 9 × 60.',
          histoire: 'En une minute, cela remplirait plus de trois baignoires. Et la rivière coule jour et nuit : l’eau de la pluie revient toujours.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
