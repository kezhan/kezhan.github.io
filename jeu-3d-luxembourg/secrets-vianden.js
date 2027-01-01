/* Le château de Vianden : les mesures, le cercle partagé, le toit et la neige, le miroir, et les textes. Aucun dessin ici.
 * Les mesures et leurs sources : outils-jeux/sources.md. verifier.js refait chaque réponse. */
(function (racine) {
  'use strict';
  var S = { LONG: 90, SALLE: 30, SALLEL: 10, COTES: 10, TROU: 6 };
  // dix piliers posés en tournant de a degrés à chaque fois : 0 le cercle est fermé, -1 il reste un trou, 1 ils se marchent dessus
  S.cercle = function (a, n) { return Math.sign(a * (n || S.COTES) - 360); };
  // un toit : la neige du modèle glisse à partir de 45 degrés ; plus il est pointu, plus il faut d'ardoises
  S.GLISSE = 45; S.ASSEZ = 56; S.glisse = function (a) { return a >= S.GLISSE; }; S.ardoises = function (a) { return Math.round(40 / Math.cos(a * Math.PI / 180)); };
  // le mur à réparer : 8 colonnes, 5 rangées (0 en bas), la fenêtre au milieu ; les pierres rouges de gauche ont leur jumelle à droite
  S.COL = 8; S.RANG = 5; S.trou = function (c, r) { return c > 1 && c < 6 && r < 3; }; S.ROUGES = [[1, 0], [0, 1], [1, 3], [3, 3], [0, 4]];
  S.jumelle = function (p) { return [S.COL - 1 - p[0], p[1]]; };
  S.fautes = function (l) { var k = function (p) { return p.join(); }, b = S.ROUGES.map(S.jumelle).map(k), m = l.map(k); return { trop: m.filter(function (p) { return b.indexOf(p) < 0; }).length, manque: b.filter(function (p) { return m.indexOf(p) < 0; }).length }; };

  S.LISTE = [
    { id: 'toit', lieu: 'Le petit toit', nom: 'Le secret du toit', signe: 'Un petit toit, couvert de neige. Pourquoi ceux du château sont-ils si pointus ?', bouton: 'Régler le toit', formule: 'un toit en pente laisse partir l’eau et la neige', sert: 'Une maison dure longtemps si son toit reste sec. C’est la première chose à réparer.', vrai: 'Pose un peu de neige ou de sable sur une planche. Penche-la doucement, avec un grand. À quel moment tout glisse ?',
      petit: { q: 'Il neige ! Sur quel toit la neige glisse-t-elle ?', choix: [['toitPointu', 'Le toit pointu'], ['toitPlat', 'Le toit plat']], bon: 0, aide: 'Sur le toit plat, la neige reste là.', histoire: 'Oui ! Sur un toit pointu, la neige glisse et tombe par terre.', vrai: 'Penche un livre et pose un bouton dessus. Quand glisse-t-il ?' },
      cp: { q: 'Le toit a 2 rangées de 6 ardoises. Combien d’ardoises en tout ?', objets: ['ardoise', 6, 6], dessous: 2, choix: [11, 12, 13], bon: 12, aide: '6 et 4 font 10. Il en reste 2.', histoire: 'Les ardoises se posent comme des écailles, et la pluie glisse dessus.', formule: '6 + 6 = 12' },
      ce2: { q: 'Un petit toit a 8 rangées de 10 ardoises. Combien d’ardoises en tout ?', bon: 80, unite: 'ardoises', aide: '8 fois 1 dizaine, cela fait 8 dizaines.', histoire: 'Plus le toit est pointu, plus il est grand, et plus il faut d’ardoises.', formule: '8 × 10 = 80' },
      niveaux: [
        { q: 'Trouve la pente qui fait tomber la neige, sans gaspiller les ardoises.', aide: 'La neige est encore là. Fais un toit plus pointu.',
          histoire: 'Trop plat, la neige reste et pèse lourd. Trop pointu, il faut beaucoup d’ardoises. Ceux qui bâtissent cherchent toujours le bon milieu.' },
        { q: 'Une salle fait 10 mètres de large. Du mur au milieu, il y a 5 mètres. Le toit monte de 2 mètres à chaque mètre. Quelle est sa hauteur au milieu ?', bon: 10, unite: 'm', dessin: 1, formule: 'hauteur = pente × distance', sert: 'Une rampe, une piste de ski, une route de montagne : la pente dit combien on monte à chaque mètre.', vrai: 'Cherche un panneau de route avec une pente, comme 10 %. Cela veut dire : 10 mètres plus haut tous les 100 mètres.',
          aide: '1 mètre plus loin : 2 mètres plus haut. 2 mètres plus loin : 4 mètres. Continue jusqu’à 5.',
          histoire: 'En 1820, ce château a été vendu morceau par morceau. Une fois le toit parti, la pluie est entrée partout. Le grand château est devenu une ruine.' },
        { q: 'Une poutre va du mur jusqu’en haut du toit : 6 mètres sur le côté, 8 mètres vers le haut. Quelle est la longueur de la poutre ?', bon: 10, unite: 'm', dessin: 2, formule: 'poutre × poutre = côté × côté + hauteur × hauteur', sert: 'Le charpentier connaît la longueur de la poutre avant de la couper.', vrai: 'Mesure les deux côtés d’une feuille de papier, puis sa diagonale. Vérifie la règle avec une calculatrice.',
          aide: '6 × 6 = 36 et 8 × 8 = 64. Ensemble : 100. Quel nombre, multiplié par lui-même, donne 100 ?',
          histoire: 'C’est la règle de Pythagore. Depuis 1977, le château appartient à tout le pays. On a refait les toits, puis les salles, et on le visite de nouveau.' }] },
    { id: 'miroir', lieu: 'Le mur cassé', nom: 'Le secret du miroir', signe: 'Une moitié de mur est refaite, l’autre pas. Comment savoir où vont les pierres ?', bouton: 'Aider les maçons', formule: 'chaque pierre a sa jumelle, à la même distance de la ligne', sert: 'On retrouve ainsi un morceau de vase, de mosaïque ou de mur qui a disparu.', vrai: 'Plie une feuille en deux et découpe une forme sur le pli. Ouvre : les deux moitiés sont jumelles.',
      petit: { q: 'Quel papillon est pareil des deux côtés ?', choix: [['papillonAutre', 'Celui-ci'], ['papillonPareil', 'Celui-là']], bon: 1, aide: 'Regarde bien ses ailes : elles ne sont pas pareilles.', histoire: 'Oui ! Ses deux ailes sont pareilles, comme dans un miroir.', vrai: 'Plie une feuille avec de la peinture dedans, et ouvre-la. Surprise !' },
      cp: { q: 'Il y a 5 pierres à gauche. À droite, c’est pareil, comme dans un miroir. Combien de pierres en tout ?', objets: ['pierre', 5, 5], dessous: 2, choix: [8, 10, 12], bon: 10, aide: '5 et 5, c’est comme les doigts de tes deux mains.', histoire: 'Si un côté est cassé, on regarde l’autre pour le refaire.', formule: '5 + 5 = 10' },
      ce2: { q: 'Un mur est pareil des deux côtés. Il a 40 pierres en tout. Combien de pierres d’un seul côté ?', bon: 20, unite: 'pierres', aide: 'Cherche la moitié de 40 : 4 dizaines, partagées en deux.', histoire: 'Ce château a été une ruine. On l’a réparé en cherchant des indices, comme un détective.', formule: '40 ÷ 2 = 20' },
      niveaux: [
        { q: 'La ficelle est au milieu. Touche les pierres de droite qui doivent être rouges, comme dans un miroir.', aide: 'Compte les pierres entre la rouge et la ficelle. Fais pareil de l’autre côté, sur la même rangée.',
          histoire: 'Pour refaire un château en ruine, on cherche des indices : une pierre tombée, un vieux dessin, ou la moitié qui reste. Puis on répare doucement.' },
        { q: 'Une arche a 25 pierres en tout. Une seule est au milieu, tout en haut. Combien y en a-t-il de chaque côté ?', bon: 12, unite: 'pierres', dessin: 1, formule: 'un côté = (tout − le milieu) ÷ 2', sert: 'Pour mettre un tableau au milieu d’un mur, on calcule pareil : ce qui reste, partagé en deux.', vrai: 'Prends 11 cailloux et fais une forme avec un seul au milieu. Combien de chaque côté ?',
          aide: 'Enlève d’abord la pierre du milieu : 25 − 1 = 24. Puis partage en deux.',
          histoire: 'La pierre du milieu s’appelle la clé. Dans la galerie du château, les fenêtres ont la forme d’un trèfle : la moitié gauche et la moitié droite sont jumelles.' },
        { q: 'Sur le plan, 1 centimètre veut dire 2 mètres. La salle des Chevaliers y mesure 15 centimètres. Quelle est sa vraie longueur ?', bon: 30, unite: 'm', dessin: 2, formule: 'vraie longueur = longueur sur le plan × l’échelle', sert: 'Une carte, un plan de maison, une maquette : l’échelle donne la vraie taille.', vrai: 'Dessine le plan de ta chambre : 1 carreau pour 1 pas. Ton lit entre-t-il dedans ?',
          aide: '10 centimètres font 20 mètres. Et 5 centimètres font 10 mètres. Ajoute les deux.',
          histoire: 'La vraie salle mesure environ 30 mètres sur 10. Il y a de la place pour de très grandes fêtes !' }] },
    { id: 'dix', lieu: 'La chapelle', nom: 'Le secret du cercle', signe: 'Cette chapelle n’a pas quatre murs. Combien en a-t-elle, et comment les poser bien ?', bouton: 'Poser les piliers', formule: 'un tour complet = 360 degrés', sert: 'Pour partager une tarte, planter des fleurs en rond ou dessiner une étoile, on partage 360.', vrai: 'Avec un grand, trace un cercle à la craie autour d’un bâton et d’une ficelle. Place 10 cailloux à la même distance.',
      petit: { q: 'Où les piliers sont-ils en rond ?', choix: [['piliersRond', 'Ici'], ['piliersLigne', 'Là']], bon: 0, aide: 'Ceux-là sont en ligne. Cherche le rond.', histoire: 'Oui ! Dans la chapelle, les piliers font un rond, comme une ronde.', vrai: 'Fais une ronde avec tes amis, ou avec tes peluches.' },
      cp: { q: 'Il faut 10 murs pour fermer le cercle. 7 sont déjà posés. Combien en manque-t-il ?', objets: ['cote', 'oooooooxxx'], choix: [2, 3, 4], bon: 3, aide: 'Les murs pâles ne sont pas encore posés. Compte-les.', histoire: 'La chapelle a vraiment dix côtés. C’est presque un rond !', formule: '10 − 7 = 3' },
      ce2: { q: 'Un tour complet, c’est 360 degrés. Combien de degrés pour un demi-tour ?', bon: 180, unite: 'degrés', aide: 'Cherche la moitié de 360 : la moitié de 300, puis la moitié de 60.', histoire: 'Après un demi-tour, tu regardes juste derrière toi. Essaie !', formule: '360 ÷ 2 = 180' },
      niveaux: [
        { q: 'Dix piliers en rond, bien réguliers. De combien faut-il tourner entre deux piliers ? Règle, puis pose.', aide: 'Un tour complet fait 360 degrés. Partage-le en 10.', formule: 'entre deux piliers = 360 ÷ nombre de piliers',
          histoire: 'Dix fois 36, et le cercle se ferme juste ! La chapelle de Vianden a vraiment dix côtés. Elle a été bâtie il y a plus de huit siècles.' },
        { q: 'Au milieu du sol, il y a un trou. Ses coins sont à 60 degrés l’un de l’autre. Combien de côtés a-t-il ?', bon: 6, unite: 'côtés', dessin: 1, formule: 'nombre de côtés = 360 ÷ l’angle',
          aide: '60, 120, 180… Compte les bonds de 60 jusqu’à 360.',
          histoire: 'La chapelle a deux étages. Les seigneurs priaient en haut, et les autres en bas. Par le trou à six côtés, ceux d’en bas entendaient tout.' },
        { q: 'Une horloge a 12 heures en rond. De combien de degrés tourne la grande aiguille entre deux chiffres ?', bon: 30, unite: 'degrés', dessin: 2, vrai: 'Regarde une horloge à aiguilles à 3 heures pile : les deux aiguilles font un coin bien droit, 90 degrés.',
          aide: 'Partage 360 en 12. 12 × 3 = 36, alors 12 × 30 = 360.',
          histoire: '360 se partage très bien : par 2, 3, 4, 5, 6, 8, 9, 10 et 12. C’est bien pratique pour couper un cercle.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
