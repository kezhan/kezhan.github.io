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
      petit: { q: 'Le rocher a des rayures. Qui lui ressemble ?', choix: [['pomme', 'La pomme'], ['gateau', 'Le gâteau']], bon: 1, aide: 'La pomme n’a pas de rayures. Regarde le gâteau !', histoire: 'Oui ! Le rocher est fait de couches, posées l’une sur l’autre.', vrai: 'Empile des serviettes de toutes les couleurs, et regarde le bord.' },
      cp: { q: 'Le rocher a 3 couches claires, 4 couches foncées, et encore 2 couches claires. Combien de couches en tout ?', objets: ['couche', 3, 4, 2], choix: [8, 9, 10], bon: 9, aide: '3 et 4 font 7. Ajoute 2.', histoire: 'Chaque couche, c’est du sable tombé au fond d’une mer, il y a très, très longtemps.', formule: '3 + 4 + 2 = 9' },
      ce2: { q: 'Le sable est tombé au fond de la mer, couche après couche. Quelle couche est la plus vieille ?', choix: ['Celle du haut', 'Celle du milieu', 'Celle du bas'], bon: 2, aide: 'Pense à une pile de livres. Lequel as-tu posé en premier ?', histoire: 'La première couche est tombée au fond. Les autres se sont posées dessus. Un rocher se lit de bas en haut !', formule: 'en bas = le plus vieux' },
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
      petit: { q: 'On veut faire rouler la pierre. Laquelle ?', choix: [['meuleRonde', 'La pierre ronde'], ['pierreCarree', 'La pierre carrée']], bon: 0, aide: 'Elle a des coins : elle ne roule pas.', histoire: 'Oui, la ronde ! Au moulin, une grande pierre ronde écrase le blé.', vrai: 'Cherche ce qui roule dans ta maison : une balle, une boîte, un rouleau…' },
      cp: { q: 'Le meunier remplit 6 sacs de farine, puis encore 5 sacs. Combien de sacs en tout ?', objets: ['sac', 6, 5], choix: [10, 11, 12], bon: 11, aide: '5 et 5 font 10. Et encore 1.', histoire: 'La meule tourne et écrase le blé. Le blé devient de la farine.', formule: '6 + 5 = 11' },
      ce2: { q: 'Du clou, au milieu, jusqu’au bord de la meule, il y a 50 centimètres. Combien de centimètres d’un bord à l’autre ?', bon: 100, unite: 'cm', aide: 'Du bord au clou, il y a 50. Du clou à l’autre bord, il y a encore 50.', histoire: 'Du milieu au bord, c’est le rayon. D’un bord à l’autre, c’est le diamètre : deux fois plus.', formule: '2 × 50 = 100' },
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
      petit: { q: 'La cascade coule dans le seau. Lequel est plein ?', choix: [['seauVide', 'Celui-ci'], ['seauPlein', 'Celui-là']], bon: 1, aide: 'Dans celui-ci, il n’y a presque rien.', histoire: 'Oui ! L’eau monte jusqu’en haut. Il est lourd, maintenant.', vrai: 'Dans le bain, remplis un gobelet, puis verse-le. Écoute l’eau !' },
      cp: { q: '5 gouttes tombent dans le seau, puis encore 3 gouttes. Combien de gouttes en tout ?', objets: ['goutte', 5, 3], choix: [7, 8, 9], bon: 8, aide: 'Garde 5 dans ta tête, puis continue : 6, 7…', histoire: 'Goutte après goutte, le seau se remplit.', formule: '5 + 3 = 8' },
      ce2: { q: 'Un seau contient 10 litres d’eau. Tu en remplis 3. Combien de litres en tout ?', bon: 30, unite: 'litres', aide: '10, 20, et encore 10.', histoire: 'Un litre d’eau pèse un kilo. Trois seaux pleins, c’est très lourd !', formule: '3 × 10 = 30' },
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
