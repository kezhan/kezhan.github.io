/* La Défense : les faits, les calculs et les textes, sans aucun dessin (verifier.js les relit dans Node). Sources : outils-jeux/sources.md, « Paris et La Défense en 3D ». */
(function (racine) {
  'use strict';
  var S = {};
  // l'axe : la longitude et la latitude du milieu de chaque monument (OpenStreetMap), et ce qu'on en calcule
  S.AXE = [['Grande Arche', 2.23587, 48.89256], ['Arc de Triomphe', 2.29504, 48.87378], ['obélisque de la Concorde', 2.32113, 48.86548], ['arc du Carrousel', 2.33291, 48.86173]];
  S.metres = function (p) { return [p[1] * 111320 * Math.cos(48.877 * Math.PI / 180), -p[2] * 111195]; };
  S.ecartAxe = function (p) { var a = S.metres(S.AXE[0]), b = S.metres(S.AXE[3]), q = S.metres(p), d = Math.hypot(b[0] - a[0], b[1] - a[1]); return ((b[0] - a[0]) * (q[1] - a[1]) - (b[1] - a[1]) * (q[0] - a[0])) / d; };      // en mètres, à côté de la ligne
  S.distance = function (i, k) { var a = S.metres(S.AXE[i]), b = S.metres(S.AXE[k]); return Math.hypot(b[0] - a[0], b[1] - a[1]); };
  S.ARCHE = { l: 106.9, h: 110.9, p: 112, angle: 6.33 };
  S.PASSE = [{ nom: 'Une maison', h: 10, l: 11 }, { nom: 'L’Arc de Triomphe', h: 50, l: 45 }, { nom: 'La tour Eiffel', h: 330, l: 125 }]; S.VIDE = { h: 87, l: 70 };      // le vide de l'Arche, dans notre modèle
  S.briques = function (n, t) { return n * n * n - t * t * n; };
  S.pieds = function (n) { return n < 3 ? 'tombe' : n === 3 ? 'tient' : 'boite'; };
  S.LISTE = [
    { id: 'cube', groupe: 'L’esplanade', lieu: 'Le cube troué', nom: 'Le secret du cube', signe: 'Un petit cube en bois, avec un trou. Il ressemble à quelque chose de géant, juste derrière !', bouton: 'Regarder',
      formule: 'ce qui reste = le tout − le trou', sert: 'Un cadre, une bague, un beignet : compte tout, puis enlève le trou.', vrai: 'Avec 27 morceaux de sucre, fais un cube plein. Enlève la rangée du milieu : combien en reste-t-il ?',
      niveaux: [
        { q: 'La Grande Arche est un cube géant avec un trou. Qu’est-ce qui passe dessous ? Essaie !', formule: 'ça passe si c’est moins haut ET moins large que le trou', sert: 'Un meuble dans une porte, un camion sous un pont : on compare toujours les deux.', vrai: 'Mesure une porte : sa hauteur et sa largeur. Quel est le plus gros carton qui passe ?',
          aide: 'La tour Eiffel fait 330 mètres de haut. L’Arche entière en fait 110. Boum !', histoire: 'Le trou est si grand que la cathédrale Notre-Dame pourrait s’y abriter. L’Arche mesure 110 mètres de haut, 107 de large et 112 de long : presque un cube.' },
        { q: 'Voici un cube de 3 briques de côté. On enlève la rangée du milieu, de part en part. Combien de briques reste-t-il ?', choix: [18, 24, 26], bon: 24, unite: 'briques',
          aide: 'Le cube plein : 3 × 3 × 3 = 27 briques. Le trou en prend 3.', histoire: '27 − 3 = 24. Compter le plein puis enlever le vide, c’est plus rapide que de compter les briques une par une.' },
        { q: 'Un cube plus fin : 5 briques de côté, et un trou de 3 sur 3 qui le traverse. Combien de briques reste-t-il ?', bon: 80, unite: 'briques',
          aide: 'Le cube plein : 5 × 5 × 5 = 125. Le trou : 3 × 3 × 5 = 45.', histoire: '125 − 45 = 80. Celui-là ressemble vraiment à l’Arche : ses murs prennent environ un cinquième de sa largeur, de chaque côté.' }] },
    { id: 'axe', groupe: 'L’esplanade', lieu: 'Les trois bâtons', nom: 'Le secret de la ligne droite', signe: 'Trois bâtons rouges et blancs, tout de travers. On peut faire mieux…', bouton: 'Les aligner',
      formule: 'trois bâtons cachés l’un derrière l’autre = une ligne droite', sert: 'Pour planter une haie, poser une clôture ou tracer un terrain bien droit.', vrai: 'Plante trois bâtons dehors. Ferme un œil, et guide quelqu’un jusqu’à ce que tu n’en voies plus qu’un seul.',
      niveaux: [
        { q: 'Fais glisser le bâton du milieu. Quand la ligne est droite, tu n’en vois plus qu’un seul !', aide: 'Regarde le bâton du milieu : il doit se cacher derrière le premier.',
          histoire: 'Regarde au bout de ta ligne : l’Arc de Triomphe ! Puis viennent l’obélisque de la Concorde et l’arc du Carrousel. Sur la carte, nous avons mesuré : sur presque 8 kilomètres, aucun n’est à plus de 2 mètres de la ligne.' },
        { q: 'De la Grande Arche à l’Arc de Triomphe : 4 800 mètres. Puis 2 100 mètres jusqu’à l’obélisque, et 1 000 jusqu’au Carrousel. Combien de mètres en tout ?', choix: [6900, 7900, 8900], bon: 7900, unite: 'mètres', formule: 'distance totale = la somme des morceaux', sert: 'Un trajet avec des étapes : on ajoute les morceaux.', vrai: 'Compte tes pas de ta porte au coin de la rue, puis jusqu’à l’école. Ajoute les deux.',
          aide: '4 800 + 2 100 = 6 900. Ajoute encore 1 000.', histoire: 'Presque 8 kilomètres tout droit : environ deux heures à pied. La pyramide du Louvre, elle, n’est pas sur la ligne : elle est à une vingtaine de mètres à côté.' },
        { q: 'Mais l’Arche n’est pas tout à fait droite ! Tous les 9 mètres, elle s’écarte de la ligne d’environ 1 mètre. Elle fait 112 mètres de long. De combien s’écarte-t-elle au bout ?', choix: [4, 12, 50], bon: 12, unite: 'm', formule: 'écart au bout = longueur ÷ longueur pour un mètre d’écart', sert: 'Un tout petit angle devient un grand écart, si on va loin.', vrai: 'Trace deux lignes qui partent du même point, presque pareilles. Mesure l’écart à 5 cm, puis à 10 cm.',
          aide: 'Combien de fois 9 dans 112 ? 9 × 12 = 108.', histoire: 'L’Arche est tournée d’un peu plus de 6 degrés. Sous elle passent une route et des trains : ses pieds devaient se poser entre les deux. Et de biais, on voit mieux que c’est un cube.' }] },
    { id: 'verre', groupe: 'L’esplanade', lieu: 'La tour de verre', nom: 'Le secret des murs de verre', signe: 'Une petite tour toute en verre. Le verre, ça casse : comment peut-il porter 40 étages ?', bouton: 'La démonter',
      formule: 'le noyau et les planchers portent, le verre ferme', sert: 'Avant d’enlever un mur, un architecte se demande toujours : est-ce qu’il porte ?', vrai: 'Pose un livre sur un rouleau de carton debout. Accroche du papier autour, comme un mur. Enlève le papier : le livre reste en l’air !',
      niveaux: [
        { q: 'Voici une tour coupée en deux. Touche tout ce qu’on peut enlever sans qu’elle tombe.', aide: 'Aïe ! Ce morceau portait tout le reste. Essaie ce qui est accroché au bord.',
          histoire: 'Le verre ne porte rien du tout. Il est accroché devant, comme un rideau devant une fenêtre. C’est son nom : un mur-rideau.' },
        { q: 'Une tour a 40 étages. Chaque étage, avec son plancher, prend environ 4 mètres. Quelle est sa hauteur ?', choix: [44, 160, 400], bon: 160, unite: 'm', formule: 'hauteur = nombre d’étages × hauteur d’un étage', sert: 'Compte les étages, et tu connais la hauteur d’une tour.', vrai: 'Choisis un immeuble. Compte ses étages, et multiplie par 3 : dans une maison, un étage prend environ 3 mètres.',
          aide: '40 × 4, c’est 4 × 4 = 16, puis fois 10.', histoire: '160 mètres : c’est à peu près la taille des tours autour de toi. La tour Eiffel est encore deux fois plus haute !' },
        { q: 'Le soleil frappe une vitre en faisant un angle de 30 degrés avec elle. La lumière rebondit. Avec quel angle repart-elle ?', choix: [15, 30, 60], bon: 30, unite: 'degrés', formule: 'angle d’arrivée = angle de départ', sert: 'Un miroir, un rétroviseur, une balle contre un mur : ça repart avec le même angle.', vrai: 'Pose un petit miroir par terre et éclaire-le avec une lampe de poche. Où va la tache de lumière ? À faire avec un grand : jamais avec le soleil dans les yeux.',
          aide: 'Pense à une balle qui rebondit sur un mur : elle repart comme elle est arrivée.', histoire: 'Une tour de verre est un miroir géant. Certains jours, elle éclaire même une rue qui est à l’ombre !' }] },
    { id: 'trois', groupe: 'L’esplanade', lieu: 'Le tabouret', nom: 'Le secret des trois pieds', signe: 'Un tabouret à trois pieds… et derrière, un toit immense posé sur trois pointes. Tiens, tiens.', bouton: 'S’asseoir',
      formule: 'trois pieds = jamais bancal', sert: 'Le trépied d’un appareil photo, un tabouret, un tricycle : trois points se posent toujours.', vrai: 'Cherche une table bancale. Glisse un papier plié sous le bon pied : c’est le quatrième qui était de trop !',
      niveaux: [
        { q: 'Le sol est plein de bosses. Combien de pieds faut-il pour que le tabouret ne bouge plus ?', aide: 'Essaie un autre nombre de pieds.', histoire: 'Trois points se posent toujours ensemble. Un quatrième pied peut rester en l’air. Le toit blanc du CNIT, lui, tient sur trois points seulement !' },
        { q: 'Entre deux pointes du toit, il y a 218 mètres. Combien de mètres pour faire le tour du triangle ?', bon: 654, unite: 'mètres', formule: 'tour d’un triangle régulier = 3 × un côté', sert: 'Une clôture, un ruban : le tour, c’est la somme des côtés.', vrai: 'Marche autour d’un grand triangle tracé dehors : compte tes pas sur un côté, puis multiplie.',
          aide: '3 × 200 = 600, et 3 × 18 = 54.', histoire: 'En 1958, c’était un record du monde : aucune voûte en béton n’allait si loin sans poteau. Et la coque est mince : deux peaux de 6 centimètres, avec du vide entre les deux.' },
        { q: 'Une table bancale a quatre pieds, mais elle se pose sur trois seulement. De combien de façons peut-elle choisir ses trois pieds ?', choix: [1, 4, 12], bon: 4, unite: 'façons', formule: 'choisir 3 sur 4 = laisser 1 sur 4', sert: 'Choisir ce qu’on laisse est parfois plus facile que choisir ce qu’on prend.', vrai: 'Prends 4 fruits. De combien de façons peux-tu en choisir 3 ?',
          aide: 'Choisir trois pieds, c’est choisir celui qui reste en l’air.', histoire: 'Il y a 4 pieds, donc 4 façons d’en laisser un. Une table bancale passe de l’une à l’autre : c’est pour cela qu’elle fait clac, clac, clac.' }] }];
  if (typeof module !== 'undefined' && module.exports) module.exports = S; else racine.Secrets = S;
})(typeof window !== 'undefined' ? window : this);
