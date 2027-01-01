/* Les casemates du Bock : les mesures, la chute, la vue par un petit trou, les deux labyrinthes et les textes. Aucun dessin ici.
 * Les mesures et leurs sources : outils-jeux/sources.md. verifier.js refait chaque réponse. */
(function (racine) {
  'use strict';
  var S = { LONG: 110, LARGE: 7, PUITS: 47, SUD: 13, NORD: 12, G: 9.81, SON: 340, TROU: .6, TROUH: .5, CIEL: 40, VOLANTS: [-12, 1, 11], RAYON: 1.2 };
  S.temps = Math.sqrt(2 * S.PUITS / S.G); S.chute = function (t) { return S.G * t * t / 2; };                                  // en vrai ; le jeu arrondit à 5 × t × t
  // l'œil est à d mètres derrière le trou : voit-il en entier ce qui est à x mètres du milieu ?
  S.voit = function (x, d) { return (Math.abs(x) + S.RAYON) * d / (S.CIEL + d) <= S.TROU / 2; };
  S.vus = function (d) { return S.VOLANTS.filter(function (x) { return S.voit(x, d); }).length; };

  /* Les labyrinthes : # est un mur, S la sortie ; depart : [colonne, ligne, direction]. Directions : 0 haut, 1 droite, 2 bas, 3 gauche. */
  S.PAS = [[0, -1], [1, 0], [0, 1], [-1, 0]];
  S.LABY = [{ plan: ['###########', '#       # #', '####### # #', '# #     # S', '# # ##### #', '# # #     #', '# # ### # #', '#       # #', '###########'], depart: [1, 7, 0] },
    { plan: ['###########', '#         #', '##### # # #', '#     # # #', '# ##### # #', '# #   #   S', '# # # ### #', '#   #     #', '###########'], depart: [5, 3, 0] }];
  S.libres = function (L, x, y) { return [0, 1, 2, 3].filter(function (d) { var l = L.plan[y + S.PAS[d][1]], c = l && l[x + S.PAS[d][0]]; return !!c && c !== '#'; }); };
  // marcher dans un couloir jusqu'au prochain carrefour (ou la sortie) ; au fond d'un cul-de-sac, on fait demi-tour
  S.couloir = function (L, x, y, d) { var P = []; for (var i = 0; i < 99; i++) { x += S.PAS[d][0]; y += S.PAS[d][1]; P.push([x, y, d]); if (L.plan[y][x] === 'S') return { x: x, y: y, d: d, sortie: true, chemin: P }; var l = S.libres(L, x, y); if (l.length > 2) return { x: x, y: y, d: d, chemin: P }; if (l.length === 1) { d = l[0]; P[P.length - 1].push('fond'); } else d = l.filter(function (k) { return k !== (d + 2) % 4; })[0]; } return null; };
  // la main droite : d'abord à droite, sinon tout droit, sinon à gauche, sinon demi-tour
  S.mainDroite = function (l, d) { return [1, 0, 3, 2].map(function (k) { return (d + k) % 4; }).filter(function (k) { return l.indexOf(k) >= 0; })[0]; };

  var CHUTE = { formule: 'profondeur ≈ 5 × secondes × secondes', sert: 'Un puits, une grotte, une falaise : on les mesure sans y descendre, avec une montre.', vrai: 'Lâche une balle à hauteur de ta poitrine et filme-la au ralenti : elle touche le sol en une demi-seconde environ.' }, VUE = { formule: 'plus on est près du trou, plus on voit large', sert: 'Le judas d’une porte, l’objectif d’un appareil photo, une fenêtre : on s’approche pour tout voir.', vrai: 'Fais un petit rond avec ta main. Tiens-le loin de ton œil, puis tout près. Que vois-tu en plus ?' };
  S.LISTE = [
    { id: 'puits', lieu: 'Le puits', nom: 'Le secret du puits', signe: 'Ce puits est si profond qu’on ne voit pas le fond. Comment le mesurer sans descendre ?', bouton: 'Me pencher', formule: CHUTE.formule, sert: CHUTE.sert, vrai: CHUTE.vrai,
      petit: { q: 'Qu’y a-t-il au fond du puits ?', choix: [['flamme', 'Du feu'], ['goutte', 'De l’eau']], bon: 1, aide: 'Non, pas de feu ! On descend un seau pour boire.', histoire: 'Oui, de l’eau ! Elle est tout au fond, dans le noir.', vrai: 'Jette un caillou dans une flaque. Écoute : plouf !' },
      cp: { q: 'La corde doit descendre de 8 mètres. Elle est déjà descendue de 5 mètres. Combien de mètres reste-t-il ?', objets: ['metre', 'xxxxxooo'], choix: [2, 3, 4], bon: 3, aide: 'Les mètres pâles sont déjà faits. Compte les autres.', histoire: 'Au fond d’un puits, il y a de l’eau. Ici, il faut descendre très, très bas.', formule: '8 − 5 = 3' },
      ce2: { q: 'Ce puits descend de 47 mètres. Ta corde mesure 20 mètres. Combien de mètres de corde manque-t-il ?', bon: 27, unite: 'm', aide: 'Enlève 2 dizaines à 47.', histoire: '47 mètres, c’est comme un immeuble de quinze étages, mais vers le bas !', formule: '47 − 20 = 27' },
      niveaux: [
        { q: 'Lâche la pierre, et compte les secondes jusqu’au plouf.', suite: 'Combien de secondes as-tu comptées ?', bon: 3, choix: [2, 3, 5], unite: 'secondes', formule: 'plus la chute dure, plus le puits est profond', sert: 'On peut mesurer une distance avec du temps. Pour l’orage aussi : on compte entre l’éclair et le tonnerre.', vrai: 'Pour compter de vraies secondes, dis : « un éléphant, deux éléphants, trois éléphants ». Vérifie avec une montre.',
          aide: 'Écoute les tic-tac : un par seconde. Lâche une autre pierre et compte-les.',
          histoire: 'Trois secondes ! Ce puits descend de 47 mètres dans le rocher, comme un immeuble de quinze étages. Grâce à lui, les gens du fort avaient de l’eau sans sortir.' },
        { q: 'La règle de la chute : 5 × secondes × secondes. La pierre a mis 3 secondes. Quelle est la profondeur ?', bon: 45, unite: 'm', dessin: 1,
          aide: '2 secondes : 5 × 2 × 2 = 20. Pour 3 secondes : 5 × 3 × 3.',
          histoire: 'Tu trouves 45 mètres, et le vrai puits en fait 47. C’est très près, avec une pierre et une montre ! Il manque un petit bout de seconde.' },
        { q: 'Une pierre tombe 2 secondes, une autre 4 secondes. Combien de fois plus bas descend-elle ?', bon: 4, choix: [2, 4, 8], unite: 'fois', dessin: 2, formule: 'deux fois plus de temps = quatre fois plus bas', sert: 'Voilà pourquoi une chute devient vite dangereuse, et pourquoi une voiture deux fois plus rapide a besoin de bien plus de place pour s’arrêter.', vrai: 'Fais rouler une bille sur une longue planche à peine penchée. Regarde-la bien : elle va de plus en plus vite.',
          aide: '5 × 2 × 2 = 20 mètres, et 5 × 4 × 4 = 80 mètres. Dans 80, combien de fois 20 ?',
          histoire: 'Galilée a trouvé cette règle il y a quatre cents ans, en faisant rouler des billes sur une pente pour les ralentir.' }] },
    { id: 'trou', lieu: 'Le petit trou', nom: 'Le secret du petit trou', signe: 'Un mur, et un tout petit trou. À quoi sert une fenêtre si petite ?', bouton: 'Regarder par le trou', formule: VUE.formule, sert: VUE.sert, vrai: VUE.vrai,
      petit: { q: 'Où met-on l’œil pour tout voir ?', choix: [['oeilPres', 'Tout près'], ['oeilLoin', 'Très loin']], bon: 0, aide: 'De loin, on ne voit presque rien. Approche-toi du trou !', histoire: 'Oui, tout près ! Par un petit trou, on voit un grand paysage.', vrai: 'Regarde par un rouleau de carton. Approche-le de ton œil.' },
      cp: { q: 'Par le trou, tu vois 4 oiseaux. Dehors, 5 autres se cachent. Combien d’oiseaux en tout ?', objets: ['oiseau', 4, 5], choix: [8, 9, 10], bon: 9, aide: 'Pars du plus grand paquet : 5, puis 6, 7, 8…', histoire: 'Colle ton œil au trou, et tu verras aussi les oiseaux cachés.', formule: '4 + 5 = 9' },
      ce2: { q: 'Par le trou, tu vois 40 mètres de vallée. Tu recules, et tu en vois deux fois moins. Combien de mètres vois-tu ?', bon: 20, unite: 'm', aide: 'Deux fois moins, c’est la moitié. Partage 40 en deux.', histoire: 'Plus ton œil est loin du trou, moins tu vois de choses. Le trou n’a pas changé : toi, oui.', formule: '40 ÷ 2 = 20' },
      niveaux: [
        { q: 'Trois cerfs-volants volent dehors. Avance ou recule, pour les voir tous les trois en entier par le petit trou.',
          aide: 'Tu es trop loin : le trou cache presque tout. Rapproche ton œil du mur.',
          histoire: 'Celui qui garde le fort colle son œil au trou : il voit toute la vallée. Dehors, on ne voit qu’un petit point noir. Il voit sans être vu.' },
        { q: 'Par ce trou, à 2 mètres de ton œil, tu vois 1 mètre de large. À 4 mètres, tu vois 2 mètres. Et à 100 mètres ?', bon: 50, unite: 'm', dessin: 1, formule: 'deux fois plus loin = deux fois plus large', sert: 'Avec deux lignes droites qui s’écartent, on calcule ce que l’on ne peut pas mesurer.', vrai: 'Regarde un mur à travers un rouleau en carton, à un pas, puis à trois pas. Le rond que tu vois grandit-il ?',
          aide: 'C’est toujours la moitié de la distance. La moitié de 100 ?',
          histoire: 'Un trou de 50 centimètres, l’œil à 1 mètre, et 50 mètres de vallée ! Les ouvertures du Bock étaient petites. On les a agrandies en 1867, quand le fort a été démonté.' },
        { q: 'Ton œil est maintenant deux fois plus près du trou. Quelle largeur vois-tu à 100 mètres ?', bon: 100, unite: 'm', dessin: 2, formule: 'deux fois plus près du trou = deux fois plus de vue', vrai: 'Colle presque ton nez à une fenêtre, puis recule de trois pas. Qu’est-ce qui a disparu ?',
          aide: 'Tu voyais 50 mètres. Deux fois plus près, tu vois deux fois plus : 50 × 2.',
          histoire: 'En faisant un seul petit pas, on voit deux fois plus de choses. Parfois, il suffit de changer de place.' }] },
    { id: 'main', lieu: 'Le couloir noir', nom: 'Le secret de la main', signe: 'Une main est peinte près d’un couloir tout noir. Pourquoi une main ?', bouton: 'Entrer avec une lampe', formule: 'une main sur le mur, toujours la même : tu trouves la sortie', sert: 'Un labyrinthe de maïs, un couloir sans lumière : une règle simple vaut mieux que tourner au hasard.', vrai: 'Dessine un labyrinthe et suis le mur de droite avec ton crayon, sans jamais le lâcher.',
      petit: { q: 'Il fait tout noir dans le couloir. Que prends-tu ?', choix: [['chapeau', 'Un chapeau'], ['lampe', 'Une lampe']], bon: 1, aide: 'Avec un chapeau, il fait encore tout noir !', histoire: 'Oui, une lampe ! Maintenant, on voit les murs de pierre.', vrai: 'Le soir, éclaire ta main devant un mur. Fais bouger l’ombre !' },
      cp: { q: 'Tu suis un couloir : 3 dalles, tu tournes, 2 dalles, tu tournes, 4 dalles. Combien de dalles en tout ?', objets: ['couloir', 3, 2, 4], choix: [8, 9, 10], bon: 9, aide: '3 et 2 font 5. Ajoute 4.', histoire: 'Dans le noir, garde une main sur le mur : tu ne te perds pas.', formule: '3 + 2 + 4 = 9' },
      ce2: { q: 'Sous la ville, il y a eu 23 kilomètres de galeries. Il en reste 17. Combien de kilomètres ont disparu ?', bon: 6, unite: 'km', aide: 'De 17 à 20, il y a 3. De 20 à 23, il y a 3.', histoire: 'Et 17 kilomètres de couloirs, c’est encore énorme : plusieurs heures de marche !', formule: '23 − 17 = 6' },
      niveaux: [
        { q: 'Garde ta main droite sur le mur, la main orange. Quel couloir prends-tu ?',
          aide: 'Regarde la main orange : elle touche le mur. Prends le premier couloir qui s’ouvre de son côté.',
          histoire: 'La main droite a suivi le mur jusqu’à la sortie, même au fond des impasses. Sous la ville, il y a eu 23 kilomètres de galeries : il en reste 17. Mieux valait une bonne règle !' },
        { q: 'Ici, la main droite tourne en rond autour d’un gros pilier. Autre idée : marque chaque couloir à la craie, et prends toujours le moins marqué.', formule: 'laisse une marque, et choisis le chemin le moins marqué', sert: 'Pour chercher un objet perdu, on fait pareil : on note les endroits déjà fouillés.', vrai: 'Vous cherchez quelque chose à la maison ? Notez chaque pièce déjà vue. On ne cherche pas deux fois au même endroit.',
          aide: 'Compte les traits blancs à l’entrée des couloirs. Prends celui qui en a le moins.',
          histoire: 'Les marques sont une mémoire posée par terre. Les fourmis font un peu pareil, avec des odeurs.' },
        { q: 'Trois carrefours de suite, avec 2 couloirs à chaque fois. Combien de chemins en tout ?', bon: 8, unite: 'chemins', dessin: 1, formule: '3 carrefours à 2 couloirs = 2 × 2 × 2 chemins', sert: 'Les habits, les menus, les codes secrets : on multiplie les choix.', vrai: 'Avec 2 pantalons, 2 pulls et 2 bonnets, combien de tenues peux-tu faire ? Essaie-les !',
          aide: 'Un carrefour : 2 chemins. Deux carrefours : 2 × 2 = 4. Et trois ?',
          histoire: 'Avec 10 carrefours, il y aurait 1 024 chemins ! Voilà pourquoi, dans une vraie galerie, on suit toujours le guide.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
