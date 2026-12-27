/* Académia : les grands bâtiments, quand le village est vu en 3D (ticket D6). La porte d'une maison ouvre alors sur un
   grand lieu en volume, à traverser jusqu'au trésor, au lieu d'une seule pièce plate :
     au Dojo, le hall, le bassin et son pont, la salle haute et ses leviers, le trésor ; à Albion, le quai, le bateau, l'île et son phare ;
     à Germania, la gare et ses trains, la maison-horloge et ses engrenages, la tour ;
     au Duché, le pont-levis, la cour, la salle des fêtes, les souterrains, la terrasse du donjon.
   C'est la même scène que le village (js/jeu/monde.js) et la même grille de cases : on y marche pareil. En plus, chaque case
   a une hauteur (hauteurCase) et des passages sont fermés : la porte, le pont, l'escalier, la grille. Un passage s'ouvre
   quand l'enfant répond juste aux questions de la maison, à son niveau (js/maison_chose.js, questionChose).
   Ce qui est gagné reste gagné : P().maisons.grands[région] = {tour, p: {passage: bonnes réponses}, prix}. Le grand coffre
   donne une ceinture (une couleur par tour) ; le gong, si l'enfant le veut, referme les passages pour un tour plus long.
   Le volume lui-même : js/jeu3d/batiment3d.js. En 2D, la maison garde sa pièce (js/jeu/carte_maison.js). */
const COFFRE = {besoin: 1, prix: 2, bonus: true, nom: "le petit coffre", w: 1, h: 1, dit: "Un petit coffre ! Réponds juste pour l'ouvrir.", fait: "Le coffre s'ouvre !"};
const LEVIER = {besoin: 1, w: 1, h: 1, dit: "Un levier ! Réponds juste pour l'abaisser.", fait: "Clac ! Le levier est baissé."};
const TRESOR = {id: "tresor", nom: "le grand coffre", x: 21, y: 2, w: 2, h: 1, devant: [21, 3], besoin: 1, prix: 5, astre: 2.5, doigt: .45, dit: "Le grand coffre du trésor ! Une dernière question.", fait: "Le trésor est à toi !"};
/* A plan, in tiles of the grid (one unit = one tile): sols [x0, x1, y0, y1, height] and pentes, the ground; libres [x0, x1, y0, y1], the tiles
   where one walks; pris, what stands there; choses, the places of the four things; passages: {x, y, w, h: its tiles, devant: where the hero
   stands, besoin: answers needed, ferme: it bars the way, apres: opened by these others (touched, it asks their question itself), bonus: not on the way, astre: height of its star,
   doigt: height where the robot touches it}. */
const GRANDS = {
  dojo: {
    prix: {un: "une autre ceinture", est: k => `la ceinture ${k} accrochée au mur`}, notions: {
      pierres: ["comparer_quantites", "add_10", "add_20", "tables_2_5_10"], porte: ["denombrer_10", "add_10", "add_20", "add_100"], coffre_g: ["doubles_moities", "partage", "fractions_parts"], coffre_d: ["complements_10", "tables_2_5_10", "tables_toutes"],
      pont: ["complements_10", "add_10", "add_20", "add_100"], escalier: ["comparer_quantites", "comparer_20", "comparer_100", "ranger_10000"],
      levier_g: ["doubles_moities", "tables_2_5_10", "tables_toutes"], levier_d: ["partage", "fractions_parts", "fraction_quantite"]},
    arrivee: ["Touche l'étang ! Des pierres sortent de l'eau quand tu réponds.", "Tout au fond du Dojo, il y a un trésor. Sur le chemin, un étang, une porte, un pont, un escalier et une grille : chacun s'ouvre quand tu réponds juste !"],
    plan: {
      taille: [44, 50], sols: [[8, 36, 32, 50, 0], [14, 30, 24, 32, 0], [14, 20, 21, 24, 2], [24, 30, 21, 24, 2], [14, 30, 12, 21, 2], [14, 20, 9, 12, 4], [24, 30, 9, 12, 4], [14, 30, 0, 9, 4]],
      pentes: [{x0: 20, x1: 24, y0: 21, y1: 24, h0: 0, h1: 2}, {x0: 20, x1: 24, y0: 9, y1: 12, h0: 2, h1: 4}],
      libres: [[9, 34, 32, 36], [9, 34, 42, 48], [21, 22, 31, 31], [14, 29, 25, 30], [20, 23, 21, 23], [14, 18, 21, 23], [25, 29, 21, 23], [14, 29, 19, 20], [14, 29, 12, 14], [14, 18, 9, 10], [25, 29, 9, 10], [14, 29, 6, 8], [14, 29, 1, 4]],
      pris: [[10, 34], [11, 34], [32, 34], [33, 34], [10, 45], [11, 45], [32, 45], [33, 45], [19, 33], [24, 33], [19, 43], [24, 43], [19, 47], [24, 47], [14, 33], [15, 33], [28, 33], [29, 33], [14, 44], [28, 44], [29, 44], [14, 20], [29, 20], [14, 12], [29, 12], [18, 12], [25, 12], [14, 6], [29, 6], [18, 6], [25, 6], [14, 1], [29, 1], [14, 30], [29, 30], [29, 25]],
      choses: [[15, 25], [18, 25], [15, 28], [27, 28]],
      passages: [
        {id: "pierres", nom: "l'étang", x: 21, y: 37, w: 2, h: 5, devant: [21, 42], besoin: 2, ferme: true, astre: 1.6, doigt: 0, dit: "Pour traverser l'étang, il faut des pierres. Chaque bonne réponse en fait sortir de l'eau !", encore: "Des pierres sont sorties ! Encore une réponse.", fait: "Le chemin de pierres est prêt : traverse l'étang !"},
        {id: "porte", nom: "la grande porte", x: 21, y: 24, w: 2, h: 1, devant: [21, 25], besoin: 1, ferme: true, astre: 3.7, doigt: 1.2, dit: "La porte est fermée. Réponds juste, et elle s'ouvre !", fait: "La porte s'ouvre !"},
        {...COFFRE, id: "coffre_g", x: 15, y: 22, devant: [16, 22]}, {...COFFRE, id: "coffre_d", x: 28, y: 22, devant: [27, 22]},
        {id: "pont", nom: "le pont", x: 21, y: 15, w: 2, h: 4, devant: [21, 19], besoin: 2, ferme: true, doigt: -.1, dit: "Le pont n'a plus de planches. Chaque bonne réponse en pose !", encore: "Des planches sont posées ! Encore une réponse.", fait: "Le pont est entier, tu peux passer !"},
        {id: "escalier", nom: "l'escalier", x: 20, y: 9, w: 4, h: 3, devant: [21, 12], besoin: 2, ferme: true, doigt: 0, dit: "Les marches sont rentrées dans le sol. Chaque bonne réponse les fait monter !", encore: "Les marches montent ! Encore une réponse.", fait: "L'escalier est monté !"},
        {...LEVIER, id: "levier_g", nom: "le levier de gauche", x: 15, y: 9, devant: [16, 9]}, {...LEVIER, id: "levier_d", nom: "le levier de droite", x: 28, y: 9, devant: [27, 9]},
        {id: "grille", nom: "la grille", x: 21, y: 5, w: 2, h: 1, devant: [21, 6], ferme: true, doigt: 1.2, apres: ["levier_g", "levier_d"], dit: "", fait: "La grille se lève !"},
        TRESOR, {id: "gong", nom: "le gong", x: 26, y: 2, w: 2, h: 1, devant: [26, 3], gong: true, doigt: 1.6, dit: "Dong ! Quel beau son !"}]}},
  albion: {
    prix: {un: "un autre pavillon", est: k => `le pavillon ${({blanche: "blanc", verte: "vert", bleue: "bleu", noire: "noir"})[k] || k} hissé près du phare`}, notions: {
      tournant: ["en_salutations", "en_ecole", "en_couleurs"], passerelle: ["en_salutations", "en_couleurs"], coffre_g: ["en_nourriture"], coffre_d: ["en_ecole"], barre: ["en_nombres", "en_jours"], escalier: ["en_animaux", "en_nourriture"],
      levier_g: ["en_couleurs", "en_jours"], levier_d: ["en_nombres", "en_ecole"]},
    arrivee: ["Touche le pont ! Il tourne quand tu réponds.", "Traverse le port, monte sur le bateau et va jusqu'au phare de l'île. La passerelle, la barre, les marches : tout bouge quand tu réponds juste !"],
    plan: {
      taille: [44, 50], sols: [[8, 36, 32, 50, 0], [14, 30, 24, 32, 0], [15, 29, 16, 22, 1.2], [21, 23, 14, 16, 1.2], [14, 30, 9, 14, 1.2], [14, 30, 0, 9, 3.2]],
      pentes: [{x0: 21, x1: 23, y0: 22, y1: 24, h0: 0, h1: 1.2}, {x0: 20, x1: 24, y0: 9, y1: 12, h0: 1.2, h1: 3.2}],
      libres: [[9, 34, 32, 36], [9, 34, 42, 48], [21, 22, 31, 31], [14, 29, 25, 30], [21, 22, 24, 24], [16, 27, 17, 20], [21, 22, 16, 16], [21, 22, 21, 21], [14, 29, 12, 13], [14, 18, 9, 11], [25, 29, 9, 11], [14, 29, 6, 7], [21, 22, 8, 8], [14, 29, 1, 4]],
      pris: [...[9, 10, 11, 12, 13, 30, 31, 32, 33, 34].flatMap(x => [32, 33, 34].map(y => [x, y])), ...[9, 10, 11, 12, 13].flatMap(x => [43, 44, 45].map(y => [x, y])), [27, 43], [28, 43], [27, 44], [28, 44], [33, 46], [18, 33], [25, 33], [18, 43], [25, 47], [18, 47], [18, 17], [26, 17], [16, 17], [27, 17], [14, 13], [29, 13], [14, 9], [29, 9], [18, 9], [25, 9], [14, 1], [29, 1], ...[16, 17, 18, 19].flatMap(x => [1, 2, 3].map(y => [x, y])), [14, 30], [29, 30], [14, 25]],
      choses: [[15, 25], [18, 25], [15, 28], [27, 28]], habitant: [24, 27],
      passages: [
        {id: "tournant", nom: "le pont tournant", x: 21, y: 37, w: 2, h: 5, devant: [21, 42], besoin: 2, ferme: true, astre: 2.4, doigt: .1, dit: "Le pont tournant est ouvert pour les bateaux. Chaque bonne réponse le fait tourner !", encore: "Le pont tourne ! Encore une réponse.", fait: "Clac ! Le pont est en place : traverse le port !"},
        {id: "passerelle", nom: "la passerelle", x: 21, y: 22, w: 2, h: 2, devant: [21, 24], besoin: 1, ferme: true, astre: 2.6, doigt: .5, dit: "La passerelle est relevée. Réponds juste, et elle descend !", fait: "La passerelle est posée : monte à bord !"},
        {...COFFRE, id: "coffre_g", x: 16, y: 19, devant: [17, 19]}, {...COFFRE, id: "coffre_d", x: 27, y: 19, devant: [26, 19]},
        {id: "barre", nom: "la barre", x: 24, y: 18, w: 1, h: 1, devant: [24, 19], besoin: 2, astre: 2.6, doigt: 1.2, dit: "Prends la barre ! Chaque bonne réponse rapproche l'île.", encore: "L'île approche ! Encore une réponse.", fait: "Terre ! Le bateau touche l'île."},
        {id: "ponton", nom: "le ponton", x: 21, y: 14, w: 2, h: 2, devant: [21, 16], ferme: true, doigt: 0, apres: ["barre"], dit: "", fait: ""},
        {id: "escalier", nom: "les marches", x: 20, y: 9, w: 4, h: 3, devant: [21, 12], besoin: 2, ferme: true, doigt: 0, dit: "Des marches dorment dans le rocher. Chaque bonne réponse les réveille !", encore: "Les marches sortent du rocher ! Encore une réponse.", fait: "Tu peux monter au phare !"},
        {...LEVIER, id: "levier_g", nom: "le volet de gauche", x: 15, y: 6, devant: [16, 6], dit: "Ce levier ouvre un volet du phare. Réponds juste !", fait: "Clac ! Un volet du phare s'ouvre."}, {...LEVIER, id: "levier_d", nom: "le volet de droite", x: 28, y: 6, devant: [27, 6], dit: "Ce levier ouvre un volet du phare. Réponds juste !", fait: "Clac ! Un volet du phare s'ouvre."},
        {id: "grille", nom: "la barrière", x: 21, y: 5, w: 2, h: 1, devant: [21, 6], ferme: true, doigt: .5, apres: ["levier_g", "levier_d"], dit: "", fait: "La barrière s'ouvre !"},
        {...TRESOR, fait: "Le trésor est à toi, et le phare s'allume !"}, {id: "gong", nom: "la cloche du bateau", x: 26, y: 2, w: 2, h: 1, devant: [26, 3], gong: true, doigt: 1.4, dit: "Ding ding ! Tout le port l'entend."}]}},
  germania: {
    prix: {un: "une autre cloche", est: k => `la cloche ${k} accrochée près de la tour`}, notions: {
      train: ["de_nombres", "de_couleurs"], porte: ["de_salutations", "de_jours"], coffre_g: ["de_nourriture"], coffre_d: ["de_animaux"], pont: ["de_jours", "de_nombres"], escalier: ["de_famille", "de_meteo"],
      levier_g: ["de_ecole", "de_couleurs"], levier_d: ["de_animaux", "de_nourriture"]},
    arrivee: ["Touche les rails ! Un petit train arrive quand tu réponds.", "Traverse la gare, entre dans la maison-horloge et monte jusqu'à la tour. Les trains, le coucou, les engrenages : tout se met en marche quand tu réponds juste !"],
    plan: {
      taille: [44, 50], sols: [[8, 36, 32, 50, 0], [14, 30, 12, 32, 0], [14, 20, 9, 12, 2.4], [24, 30, 9, 12, 2.4], [14, 30, 0, 9, 2.4]], pentes: [{x0: 20, x1: 24, y0: 9, y1: 12, h0: 0, h1: 2.4}],
      libres: [[9, 34, 32, 36], [9, 34, 42, 48], [21, 22, 31, 31], [14, 29, 25, 30], [14, 29, 19, 23], [14, 29, 12, 14], [14, 18, 9, 10], [25, 29, 9, 10], [14, 29, 6, 8], [14, 29, 1, 4]],
      pris: [...[9, 10, 11, 12, 31, 32, 33, 34].flatMap(x => [32, 33, 34].map(y => [x, y])), ...[9, 10, 11, 12].flatMap(x => [43, 44, 45].map(y => [x, y])), [13, 45], [14, 45], [28, 43], [29, 43], [28, 44], [29, 44], [30, 45], [31, 45], [30, 46], [31, 46], [34, 43], [34, 44], [18, 33], [25, 33], [18, 43], [25, 43], [18, 47], [25, 47], [16, 20], [17, 20], [18, 20], [16, 21], [17, 21], [18, 21], [25, 20], [26, 20], [25, 21], [26, 21], [14, 19], [29, 19], ...[15, 16, 17, 18].flatMap(x => [1, 2].map(y => [x, y])), [29, 1], [25, 1], [14, 1]],
      choses: [[15, 25], [18, 25], [15, 28], [27, 28]], habitant: [24, 27],
      passages: [
        {id: "train", nom: "le petit train", x: 21, y: 37, w: 2, h: 5, devant: [21, 42], besoin: 2, ferme: true, astre: 1.8, doigt: 0, dit: "Pour traverser les rails, il faut des wagons. Chaque bonne réponse fait avancer un train !", encore: "Tchou tchou ! Le train avance. Encore une réponse.", fait: "Les wagons font un pont : traverse la gare !"},
        {id: "porte", nom: "la porte du coucou", x: 21, y: 24, w: 2, h: 1, devant: [21, 25], besoin: 1, ferme: true, astre: 3.2, doigt: 1.2, dit: "Le coucou garde la porte de l'horloge. Réponds juste, et il t'ouvre !", fait: "Coucou ! La porte s'ouvre."},
        {...COFFRE, id: "coffre_g", x: 15, y: 22, devant: [16, 22]}, {...COFFRE, id: "coffre_d", x: 28, y: 22, devant: [27, 22]},
        {id: "pont", nom: "la grande roue", x: 21, y: 15, w: 2, h: 4, devant: [21, 19], besoin: 2, ferme: true, doigt: -.1, dit: "Au fond de l'horloge dort une grande roue. Chaque bonne réponse la fait monter en tournant !", encore: "La roue monte ! Encore une réponse.", fait: "La grande roue est en haut : marche dessus !"},
        {id: "escalier", nom: "les marches", x: 20, y: 9, w: 4, h: 3, devant: [21, 12], besoin: 2, ferme: true, doigt: 0, dit: "Les marches sont rentrées dans l'horloge. Chaque bonne réponse les fait sortir !", encore: "Les marches sortent ! Encore une réponse.", fait: "Tu peux monter à la tour !"},
        {...LEVIER, id: "levier_g", nom: "le poids bleu", x: 15, y: 6, devant: [16, 6], doigt: 1, dit: "Ce poids remonte une horloge. Réponds juste, et il descend !", fait: "Clic, clic, clic ! Une aiguille se lève."}, {...LEVIER, id: "levier_d", nom: "le poids de cuivre", x: 28, y: 6, devant: [27, 6], doigt: 1, dit: "Ce poids remonte une horloge. Réponds juste, et il descend !", fait: "Clic, clic, clic ! Une aiguille se lève."},
        {id: "grille", nom: "les deux aiguilles", x: 21, y: 5, w: 2, h: 1, devant: [21, 6], ferme: true, doigt: .6, apres: ["levier_g", "levier_d"], dit: "", fait: "Les deux aiguilles montrent midi : le chemin est libre !"},
        {...TRESOR, fait: "Le trésor est à toi, et les danseurs de l'horloge se mettent à tourner !"}, {id: "gong", nom: "le carillon", x: 26, y: 2, w: 2, h: 1, devant: [26, 3], gong: true, doigt: 1.2, dit: "Ding, dang, dong ! Toute la montagne l'entend."}]}},
  duche: {
    prix: {un: "une autre bannière", est: k => `la bannière ${k} accrochée au donjon`}, notions: {
      pont: ["lb_nombres", "lb_jours"], porte: ["lb_salutations", "lb_famille"], coffre_g: ["lb_nourriture"], coffre_d: ["lb_animaux"], lanternes: ["lb_couleurs", "lb_nombres"], escalier: ["lb_ecole", "lb_jours"],
      levier_g: ["lb_animaux", "lb_couleurs"], levier_d: ["lb_nourriture", "lb_salutations"]},
    arrivee: ["Touche le pont du château ! Il descend quand tu réponds.", "Le pont-levis, la herse, les lanternes des souterrains, le grand bouclier : tout bouge quand tu réponds juste ! Le trésor est tout en haut, devant le donjon."],
    plan: {
      taille: [44, 50], sols: [[8, 36, 24, 50, 0], [14, 30, 20, 24, 0], [14, 20, 17, 20, 0], [24, 30, 17, 20, 0], [14, 30, 12, 17, -1.6], [14, 20, 9, 12, 1.6], [24, 30, 9, 12, 1.6], [14, 30, 0, 9, 1.6]],
      pentes: [{x0: 20, x1: 24, y0: 17, y1: 20, h0: 0, h1: -1.6}, {x0: 20, x1: 24, y0: 9, y1: 12, h0: -1.6, h1: 1.6}],
      libres: [[9, 34, 25, 35], [21, 22, 36, 36], [20, 23, 42, 48], [9, 19, 42, 42], [24, 34, 42, 42], [9, 19, 44, 44], [24, 34, 44, 44], [9, 19, 46, 46], [24, 34, 46, 46], [9, 34, 48, 48], [14, 29, 20, 23], [20, 23, 17, 19], [14, 18, 18, 19], [25, 29, 18, 19], [17, 26, 16, 16], [17, 26, 12, 12], [14, 18, 9, 10], [25, 29, 9, 10], [14, 29, 6, 8], [14, 29, 1, 4]],
      pris: [[17, 35], [18, 35], [19, 35], [24, 35], [25, 35], [26, 35], [10, 26], [10, 25], [10, 30], [10, 29], [33, 26], [33, 25], [10, 33], [33, 33], [30, 25], [31, 25], [32, 25], [30, 26], [31, 26], [32, 26], ...[30, 31, 32].flatMap(x => [29, 30].map(y => [x, y])), [13, 25], [30, 25], [16, 20], [17, 20], [26, 20], [27, 20], [15, 21], [16, 21], [17, 21], [18, 21], [25, 21], [26, 21], [27, 21], [28, 21], [17, 12], [26, 12], [17, 16], ...[17, 18, 19, 25, 26].map(x => [x, 1]), [14, 1]],
      choses: [[15, 25], [18, 25], [15, 28], [27, 28]], habitant: [24, 27],
      passages: [
        {id: "pont", nom: "le pont-levis", x: 21, y: 37, w: 2, h: 5, devant: [21, 42], besoin: 2, ferme: true, astre: 1.6, doigt: 0, dit: "Le pont-levis est levé. Chaque bonne réponse le fait descendre !", encore: "Le pont descend ! Encore une réponse.", fait: "Boum ! Le pont est baissé : entre dans le château !"},
        {id: "porte", nom: "la herse", x: 21, y: 24, w: 2, h: 1, devant: [21, 25], besoin: 1, ferme: true, astre: 3.1, doigt: 1.2, dit: "La herse ferme la salle des fêtes. Réponds juste, et elle se lève !", fait: "La herse se lève !"},
        {...COFFRE, id: "coffre_g", x: 15, y: 18, devant: [16, 18]}, {...COFFRE, id: "coffre_d", x: 28, y: 18, devant: [27, 18]},
        {id: "lanternes", nom: "les lanternes", x: 21, y: 13, w: 2, h: 3, devant: [21, 16], besoin: 2, ferme: true, astre: 2.6, doigt: .6, dit: "Qu'il fait noir dans les souterrains ! Chaque bonne réponse allume des lanternes.", encore: "On voit déjà mieux ! Encore une réponse.", fait: "Toutes les lanternes sont allumées : avance !"},
        {id: "escalier", nom: "les blocs de pierre", x: 20, y: 9, w: 4, h: 3, devant: [21, 12], besoin: 2, ferme: true, astre: 2.6, doigt: 0, dit: "Des blocs dorment dans les murs. Chaque bonne réponse les fait glisser !", encore: "Les blocs glissent ! Encore une réponse.", fait: "L'escalier est prêt : remonte à la lumière !"},
        {...LEVIER, id: "levier_g", nom: "le treuil bleu", x: 15, y: 6, devant: [16, 6], doigt: .9, dit: "Ce treuil tire la moitié du grand bouclier. Réponds juste !", fait: "Crac ! Une moitié du bouclier s'ouvre."}, {...LEVIER, id: "levier_d", nom: "le treuil rouge", x: 28, y: 6, devant: [27, 6], doigt: .9, dit: "Ce treuil tire la moitié du grand bouclier. Réponds juste !", fait: "Crac ! Une moitié du bouclier s'ouvre."},
        {id: "grille", nom: "le grand bouclier", x: 21, y: 5, w: 2, h: 1, devant: [21, 6], ferme: true, doigt: .8, apres: ["levier_g", "levier_d"], dit: "", fait: "Le lion te laisse passer !"},
        {...TRESOR, fait: "Le trésor est à toi ! Regarde le feu d'artifice !"}, {id: "gong", nom: "les trompettes", x: 27, y: 2, w: 2, h: 1, devant: [27, 3], gong: true, doigt: 1.2, dit: "Ta-ta-ta-taa ! Les trompettes du château !"}]}}
};
const CEINTURES = [["blanche", "#F7F3EA"], ["jaune", "#F7CE46"], ["orange", "#F08A3C"], ["verte", "#4CB46A"], ["bleue", "#3F7FE0"], ["marron", "#7A4A2C"], ["noire", "#2B2733"]];
const regionCourante = () => maisonDuLieu(lieuDe(P()));
const passagesDe = region => GRANDS[region].plan.passages;

// a house has its great building only where it is seen in volume
const grandOuvert = region => !!GRANDS[region] && typeof VUE === "object" && VUE.mode === "3d" && VUE.possible && !VUE.panne;
function grandDe(region){
  const m = maisonsDe(); if (!m.grands || typeof m.grands !== "object") m.grands = {};
  return m.grands[region] = m.grands[region] || {tour: 0, p: {}};
}
function reparerGrands(lu){
  const objet = v => !!v && typeof v === "object" && !Array.isArray(v), r = {}; if (!objet(lu)) return r;
  for (const [k, g] of Object.entries(lu)) if (GRANDS[k] && objet(g)) {
    const p = {}; if (objet(g.p)) for (const [i, n] of Object.entries(g.p)) if (passagesDe(k).some(q => q.id === i) && Number(n) > 0) p[i] = Math.min(9, Math.floor(Number(n)));
    // a building gone through before its garden was made: the way in is open, nobody is shut inside
    const [a, b] = passagesDe(k); if (p[b.id] && !p[a.id]) p[a.id] = 9;
    r[k] = {tour: Math.max(0, Math.min(99, Math.floor(Number(g.tour) || 0))), p};
  }
  return r;
}
// a longer way each time the gong is struck: one more answer for the bridge and the stairs, up to four
const besoinPassage = (q, region) => (q.besoin || 0) + (q.besoin > 1 ? Math.min(2, grandDe(region).tour) : 0);
const partPassage = (q, region) => q.apres ? q.apres.filter(i => passageOuvert(passage(i, region), region)).length / q.apres.length : q.gong ? 1 : Math.min(1, (grandDe(region).p[q.id] || 0) / besoinPassage(q, region));
const passageOuvert = (q, region) => partPassage(q, region) >= 1;
const passage = (id, region = regionCourante()) => passagesDe(region).find(q => q.id === id);
const ceintures = region => { const g = grandDe(region); return g.tour + (passageOuvert(passage("tresor", region), region) ? 1 : 0); };

// the height of the ground at a point of the map of the house one is in, in tiles; between two steps, the slope of the stairs
function hauteurCase(x, y){
  const g = GRANDS[regionCourante()]; if (!g) return 0;
  const m = g.plan.pentes.find(q => x >= q.x0 && x < q.x1 && y >= q.y0 && y < q.y1); if (m) return m.h0 + (m.h1 - m.h0) * Math.min(1, (m.y1 - y) / (m.y1 - m.y0) + .04);
  const s = g.plan.sols.find(q => x >= q[0] - 1 && x < q[1] + 1 && y >= q[2] && y < q[3]); return s ? s[4] : 0;
}

function construireGrandeCarte(region){
  taillerCarte(GRANDS[region].plan.taille || TAILLE_LIEU);
  const M = MAISONS[region], bas = HAUT - 1, grille = v => Array.from({length: HAUT}, () => Array(LARG).fill(v));
  const sol = grille("dehors"), bloque = grille(true), herbe = grille(null), maison = grille(null), portes = [];
  const libre = (x0, x1, y0, y1) => { for (let y = y0; y <= y1; y++) for (let x = x0; x <= x1; x++) { sol[y][x] = "plancher"; bloque[y][x] = false; } };
  const N = GRANDS[region].plan, h = M.habitant; [...N.libres, [21, 22, bas, bas]].forEach(z => libre(...z)); N.pris.forEach(([x, y]) => { bloque[y][x] = true; });
  const pnj = h && N.habitant ? [{x: N.habitant[0], y: N.habitant[1], cle: h.cle, nom: h.nom, dir: 0, dit: h.dit}] : []; pnj.forEach(n => { bloque[n.y][n.x] = true; });
  [21, 22].forEach(x => portes.push({x, y: bas, region: "sortie"}));
  const porteChef = {x: 26, y: 23, w: 2, h: 2}; [26, 27].forEach(x => { maison[24][x] = "chef"; portes.push({x, y: 25, region: "chef"}); });
  const choses = M.choses.map((c, i) => { const [x, y] = N.choses[i]; bloque[y][x] = bloque[y][x + 1] = true; return {...c, region, x, y, w: 2, h: 1, devant: {x, y: y + 1}}; });
  const carte = {sol, bloque, herbe, maison, portes, pnj, etiquettes: [], elements: [], depart: {x: 21, y: bas - 2}, interieur: region, salle: {x: 13, y: 0, w: 18, h: HAUT, mur: 0}, choses, porteChef, grand: true};
  poserPassages(carte);
  return carte;
}
// the tiles of each passage, as the game stands
function poserPassages(carte){
  passagesDe(carte.interieur).forEach(q => { const o = q.ferme && passageOuvert(q, carte.interieur); for (let y = q.y; y < q.y + q.h; y++) for (let x = q.x; x < q.x + q.w; x++) { carte.bloque[y][x] = !o; if (q.ferme) carte.sol[y][x] = "plancher"; } });
}

/* ---------- a passage touched: the question over the room, then the passage opens before the child ---------- */
if (!ECRANS.includes("passage")) ECRANS.push("passage");
const PASSAGE = {q: null, region: null, occupe: false};
function direSalle(texte){ ecrireIcones($("bullePassage"), affiche(texte)); return dire(texte); }
function annoncerPassage(texte){ return bulleVillage("sage", "", texte); }
// the passage waited for next, for the star that floats over it and for the guide
function passageSuivant(region){ return passagesDe(region).find(q => !q.bonus && !q.gong && !q.apres && !passageOuvert(q, region)) || null; }

function toucherPassage(q, region){
  if (q.gong) return toucherGong(region);
  if (passageOuvert(q, region)) return q.id === "tresor" ? annoncerPassage("Le grand coffre est vide : le trésor est déjà à toi. Tu peux commencer un nouveau tour, juste à côté !") : null;
  if (q.apres) return ouvrirPassage(q.apres.map(i => passage(i, region)).find(x => !passageOuvert(x, region)), region);      // the question at once, without going back
  return ouvrirPassage(q, region);
}
async function ouvrirPassage(q, region){
  if (PASSAGE.occupe) return;
  const m = JEU.scene.getScene("monde"), panneau = $("panneauPassage"), g = grandDe(region), c = {region, id: q.id, nom: q.nom, notions: GRANDS[region].notions[q.id] || []};
  PASSAGE.q = q; PASSAGE.region = region; PASSAGE.occupe = true; PASSAGE.quitte = false;
  montrer("passage"); $("passageTitre").textContent = majuscule(q.nom);
  try {
    await direSalle(q.dit);
    while (!PASSAGE.quitte && !passageOuvert(q, region)) {
      const e = questionChose(c); if (!e) { direSalle("Pas de question pour l'instant : reviens dans un moment !"); break; }
      const r = await Promise.race([poserQuestion(panneau, e, {titre: majuscule(q.nom), jokers: false}), new Promise(ok => { PASSAGE.sortir = () => ok(null); })]);
      if (!r) break;
      noter(e, r.juste); panneau.classList.add("cache");
      if (!r.juste) { await apresPassage("Presque ! Rien n'est perdu : voici une autre question."); continue; }
      g.p[q.id] = (g.p[q.id] || 0) + 1;
      const ouvert = passageOuvert(q, region); if (ouvert) { P().etincelles += q.prix || 1; if (typeof noterJournal === "function") noterJournal("passage", {m: region, c: q.id, n: g.tour}); }
      sauver(); if (m && m.carte && m.carte.grand) poserPassages(m.carte);
      sfx.niveau(); if (typeof jouerSon === "function") jouerSon(ouvert ? "porte" : "scintille");
      if (!ouvert) await apresPassage(q.encore || "Bravo ! Encore une réponse.");
    }
  } finally {
    PASSAGE.occupe = false; PASSAGE.sortir = null; panneau.classList.add("cache"); panneau.innerHTML = ""; window.__calme = performance.now() + 250;
    if (ecranCourant === "passage") montrer("monde");
    majBarre();
  }
  if (!passageOuvert(q, region)) return;
  if (m && m.maison && m.maison.maj) m.maison.maj();
  if (q.id === "tresor") { const n = ceintures(region), k = CEINTURES[Math.min(n, 7) - 1][0]; return annoncerPassage(`${q.fait} Cinq étincelles, et ${GRANDS[region].prix.est(k)} !`); }
  const suite = passagesDe(region).find(g => g.apres && g.fait && g.apres.includes(q.id) && passageOuvert(g, region));      // what this one has just let open
  return annoncerPassage(q.fait + (suite ? " " + suite.fait : ""));
}
const apresPassage = t => new Promise(ok => apresRedit(() => Promise.resolve(direSalle(t)).then(ok, ok)));
function fermerPassage(){ PASSAGE.quitte = true; taire(); if (PASSAGE.sortir) PASSAGE.sortir(); else montrer("monde"); }
if ($("btnFermerPassage")) $("btnFermerPassage").onclick = () => { sfx.tap(); fermerPassage(); };

// the gong: only once the treasure is won, and only if the child wants it
function toucherGong(region){
  if (typeof jouerSon === "function") jouerSon("scintille");
  if (!passageOuvert(passage("tresor", region), region)) return annoncerPassage(passage("gong", region).dit);
  const nom = regionDe(region).nom;
  return dialogue(nom, "sage", [`Tu as tout ouvert ! Veux-tu un nouveau tour, un peu plus long, pour ${GRANDS[region].prix.un} ?`], [
    {texte: "⭐ Nouveau tour", dit: "Touche Nouveau tour pour recommencer,", action: () => { const g = grandDe(region); g.tour++; g.p = {}; sauver(); const p = P(); if (p.positions) delete p.positions[lieuMaison(region)]; franchirPorte(lieuMaison(region)); }},
    {texte: "↩️ Pas maintenant", dit: "ou Pas maintenant pour te promener.", action: () => {}}], {quitter: true});
}
