/* Le campus Kinneksbond, à Mamer : les lois (balançoire, pente, bascule, miettes, spectacle, filet), les cachettes du renard et les textes. Aucun dessin ici.
 * Ce qui est vrai vient des sources de outils-jeux/sources.md ; ce qui est imaginé le dit (« Et si… ») ; ce que l'on ignore devient une mission. verifier.js refait chaque réponse. */
(function (racine) {
  'use strict';
  var S = { G: 9.81, CORDE: 1.95, PROMENADE: 260, PLACES: 480, CONTOUR: 2 };
  // une balançoire : le temps d'un aller-retour ne dépend que de la corde
  S.temps = function (l) { return 2 * Math.PI * Math.sqrt(l / S.G); }; S.corde = function (t) { return S.G * Math.pow(t / 2 / Math.PI, 2); };
  // un toboggan que l'on penche : chacun part à sa pente
  S.PART = [['Le glaçon', 8], ['Le coussin', 24], ['La botte', 44]]; S.partis = function (a) { return S.PART.map(function (p) { return a >= p[1]; }); };
  // la bascule : le poids fois la distance au milieu ; -1 l'éléphanteau reste en bas, 0 à plat, 1 c'est toi
  S.ELEPHANT = 120; S.TOI = 30; S.PRES = 1; S.bascule = function (d) { return Math.sign(S.TOI * d - S.ELEPHANT * S.PRES); };
  // les miettes : une, puis le double à chaque case
  S.miettes = function (n) { return Math.pow(2, n - 1); };
  // le spectacle : ce qui manque avant chaque geste
  S.ORDRE = ['decor', 'nuit', 'rideau', 'lune'];
  S.manque = function (a, faits) { var i = S.ORDRE.indexOf(a); for (var k = 0; k < i; k++) if (faits.indexOf(S.ORDRE[k]) < 0) return S.ORDRE[k]; return null; };
  // le filet : trois prises tiennent, deux balancent, une seule tombe
  S.tient = function (lache) { return lache === 1; };
  S.chemins = function (d, h) { return d && h ? S.chemins(d - 1, h) + S.chemins(d, h - 1) : 1; };

  // où se cache le renard (imaginé) : x, z, et ce qu'il dit ; chaque phrase dit aussi une chose vraie, ou une mission
  S.CACHES = [
    ['bateau', 3.2, 111.6, 'Coucou ! Ce bateau ne coule jamais. C’est facile : il n’a pas d’eau !'],
    ['theatre', -84.2, 226, 'Il y a 480 places dans ce théâtre. Je les ai toutes essayées. Mon derrière est très fatigué.'],
    ['piscine', -92, -48, 'Derrière ce mur, il y a la piscine de l’école. J’ai mis mes palmes… sur mes oreilles !'],
    ['cadres', -76.5, -59.5, 'Vu du ciel, ces cadres font des triangles. J’ai cherché la télé dedans : rien.'],
    ['but', -60.5, -90, 'But ! Bon, il n’y avait pas de gardien. Et pas de ballon.'],
    ['arbres', -20.5, 36.2, 'Un avion a compté les arbres au laser. Sur ce campus, il y en a environ 700. Moi, je me cache derrière un seul.'],
    ['potager', 32.6, 124, 'Tu as trouvé les bacs du potager ! J’y ai planté une frite. Elle n’a pas poussé.'],
    ['jaune', -4.8, 195.6, 'Vu du ciel, ce sol est jaune. Et moi, vu du ciel, je ressemble à une carotte.'],
    ['roue', -108, -38, 'Une roue de couleurs est peinte ici. J’ai couru en rond dessus. Maintenant, c’est le monde qui tourne !'],
    ['arbre', -121, 66, 'Je me suis caché ici pendant trois jours. Bon, trois minutes. Bon, je viens d’arriver.']];

  S.LISTE = [
    { id: 'balancoire', groupe: 'Dans les jeux', lieu: 'La balançoire', nom: 'Le secret de la balançoire', signe: 'La balançoire va trop vite pour le renard. Comment la ralentir ?', bouton: 'Ralentir la balançoire', formule: 'plus la corde est longue, plus la balançoire est lente', sert: 'Les vieilles horloges ont un balancier. Pour les ralentir, on le rend plus long.', vrai: 'Attache une clé au bout d’une ficelle et compte dix allers-retours. Recommence avec une ficelle très courte.',
      petit: { q: 'Où peut-on se balancer ?', choix: [['balancoire', 'La balançoire'], ['chaise', 'La chaise']], bon: 0, aide: 'Sur la chaise, on reste assis bien droit.', histoire: 'Oui, la balançoire ! Elle va en avant, puis en arrière.', vrai: 'Balance tes bras : devant, derrière, devant, derrière !' },
      cp: { q: 'Le renard se balance 6 fois. La souris se balance 4 fois. Combien de fois de plus, pour le renard ?', objets: ['tourne', 6, 4], dessous: 1, choix: [1, 2, 3], bon: 2, aide: 'Mets les deux rangées face à face. Compte ce qui dépasse.', histoire: 'La souris dit que ses tours à elle étaient plus jolis.', formule: '6 − 4 = 2' },
      ce2: { q: 'Un aller-retour sur la balançoire dure 3 secondes. Combien de secondes pour 8 allers-retours ?', bon: 24, unite: 'secondes', aide: 'Compte de 3 en 3, huit fois.', histoire: 'Une balançoire bat comme une horloge. Le renard, lui, a surtout mal au cœur.', formule: '8 × 3 = 24' },
      niveaux: [
        { q: 'La balançoire va trop vite pour le renard ! Qu’est-ce qui peut la ralentir ? Essaie.', aide: 'Regarde le temps d’un aller-retour. Est-ce qu’il a vraiment changé ?',
          histoire: 'Léger ou lourd, c’est presque pareil : seule la longueur de la corde compte. Un éléphant et une souris se balancent au même rythme !' },
        { q: 'Sur cette balançoire, un aller-retour dure environ 3 secondes. Combien d’allers-retours en 30 secondes ?', bon: 10, unite: 'fois', dessin: 1, formule: 'nombre de fois = temps total ÷ temps d’une fois', sert: 'Une balançoire régulière sert de montre : il suffit de compter.', vrai: 'Compte les allers-retours d’une vraie balançoire pendant que quelqu’un regarde sa montre 30 secondes.',
          aide: '1 aller-retour : 3 secondes. 2 allers-retours : 6 secondes. Et pour arriver à 30 ?',
          histoire: 'Le renard a compté aussi. Il a trouvé 11, mais il a compté son éternuement.' },
        { q: 'Pour aller 2 fois plus lentement, la corde doit être 4 fois plus longue. Cette corde fait 2 mètres. Combien de mètres faut-il ?', bon: 8, unite: 'm', dessin: 2, formule: 'temps × 2 = corde × 4', sert: 'Deux fois plus lent demande 2 × 2 fois plus de corde. Trois fois plus lent : 3 × 3.', vrai: 'Essaie avec deux ficelles : 25 centimètres et 1 mètre. La longue met deux fois plus de temps.',
          aide: 'Mets 4 cordes de 2 mètres bout à bout.',
          histoire: '8 mètres de corde : il faudrait un portique plus haut qu’une maison à deux étages. Le renard demande si on peut mettre un ascenseur.' }] },
    { id: 'glisse', groupe: 'Dans les jeux', lieu: 'Le toboggan', nom: 'Le secret de la glissade', signe: 'Et si un toboggan pouvait se pencher ? Un glaçon, un coussin et une botte attendent en haut.', bouton: 'Pencher le toboggan', formule: 'ce qui frotte beaucoup demande plus de pente', sert: 'Des chaussures qui frottent bien évitent de tomber. Un toboggan bien lisse frotte peu.', vrai: 'Pose une gomme, une pièce et un glaçon sur un plateau. Soulève doucement un côté. Qui part le premier ?', lien: ['../jeu-briques/?essai=pente', 'La pente avec des briques'],
      petit: { q: 'Qui glisse le mieux sur le toboggan ?', choix: [['botte', 'La botte'], ['glacon', 'Le glaçon']], bon: 1, aide: 'La botte accroche. Elle est faite pour ne pas glisser !', histoire: 'Oui, le glaçon ! Il est tout lisse et mouillé.', vrai: 'Glisse en chaussettes, puis pieds nus. Où glisses-tu le mieux ?' },
      cp: { q: '5 enfants attendent devant le toboggan. 4 autres arrivent. Combien d’enfants attendent ?', objets: ['enfant', 5, 4], choix: [8, 9, 10], bon: 9, aide: 'Garde 5 dans ta tête, puis continue : 6, 7, 8…', histoire: 'Et le renard fait la queue, lui aussi. C’est long, avec une si longue queue !', formule: '5 + 4 = 9' },
      ce2: { q: 'Imagine une échelle de 9 barreaux. On monte de 30 centimètres à chaque barreau. À combien de centimètres est le dernier ?', bon: 270, unite: 'cm', aide: '9 fois 3 dizaines, cela fait 27 dizaines.', histoire: 'Plus on part de haut, plus on arrive vite. Le renard a fermé les yeux.', formule: '9 × 30 = 270' },
      niveaux: [
        { q: 'Trouve la pente où le glaçon et le coussin glissent, mais pas la botte.', aide: 'Le coussin dort encore. Penche un peu plus.', trop: 'La botte est partie aussi ! Penche un peu moins.',
          histoire: 'Le glaçon frotte très peu : il part tout de suite. La botte a une semelle en caoutchouc : elle s’accroche. Et le coussin ronfle entre les deux.' },
        { q: 'Ce toboggan avance de 2 mètres chaque fois qu’il descend de 1 mètre. S’il part de 3 mètres de haut, sur combien de mètres avance-t-il ?', bon: 6, unite: 'm', dessin: 1, formule: 'distance au sol = hauteur × 2, pour cette pente', sert: 'Pour dessiner une aire de jeux, on calcule la place que prend chaque toboggan.', vrai: 'Avec un grand, mesure la hauteur d’un vrai toboggan, puis sa longueur au sol.',
          aide: '1 mètre de haut : 2 mètres au sol. 2 mètres de haut : 4 mètres au sol. Et 3 ?',
          histoire: 'Et à l’arrivée, il faut encore un petit bout tout plat. Sinon, on atterrit comme une crêpe.' },
        { q: 'Un chemin descend de 3 mètres sur 60 mètres. De combien de mètres descendrait-il sur 100 mètres ?', bon: 5, unite: 'm', dessin: 2, formule: 'pente en % = descente sur 100 mètres', sert: 'Sur les routes, 5 % veut dire : 5 mètres de descente tous les 100 mètres.', vrai: 'Cherche une route qui monte, avec un grand. Vois-tu un panneau avec un nombre et % ?',
          aide: '3 mètres sur 60, c’est 1 mètre sur 20. Combien de fois 20 dans 100 ?',
          histoire: 'Le campus n’est pas plat ! La grande cour de l’école est presque 9 mètres plus haut que le devant du théâtre. L’avion au laser l’a mesuré.' }] },
    { id: 'bascule', groupe: 'Dans les jeux', lieu: 'La bascule', nom: 'Le secret de la bascule', signe: 'Et si un éléphanteau voulait jouer à la bascule avec toi ?', bouton: 'Jouer avec lui', formule: 'poids × distance au milieu : pareil des deux côtés', sert: 'Un pied-de-biche, une brouette, des ciseaux : loin du milieu, une petite force en vaut une grande.', vrai: 'Sur une règle posée sur un crayon, équilibre 1 pièce contre 2 pièces.', lien: ['../jeu-briques/?essai=balance', 'La règle en équilibre'],
      petit: { q: 'Toi et l’éléphanteau, sur la bascule. Que se passe-t-il ?', choix: [['elephantBas', 'L’éléphanteau descend'], ['elephantHaut', 'L’éléphanteau monte']], bon: 0, aide: 'Il est bien plus lourd que toi. Il ne peut pas monter !', histoire: 'Oui ! Il est lourd, il descend. Et toi, tu montes. Youpi !', vrai: 'Prends un livre dans une main, une plume dans l’autre. Lequel est lourd ?' },
      cp: { q: 'D’un côté de la bascule, il y a 6 cubes. De l’autre, 4 cubes. Combien de cubes faut-il ajouter pour faire pareil ?', objets: ['cube', 6, 4], dessous: 1, choix: [1, 2, 3], bon: 2, aide: 'Mets les deux rangées face à face. Combien en manque-t-il dans la petite ?', histoire: 'Quand c’est pareil des deux côtés, la bascule reste bien à plat.', formule: '6 − 4 = 2' },
      ce2: { q: 'L’éléphanteau pèse 120 kilos. Un enfant pèse 30 kilos. Combien d’enfants pour faire le même poids ?', bon: 4, unite: 'enfants', aide: '30, 60, 90… Continue jusqu’à 120.', histoire: 'Mais si tu t’assois plus loin du milieu, tu peux le soulever tout seul !', formule: '120 ÷ 30 = 4' },
      niveaux: [
        { q: 'L’éléphanteau pèse autant que 4 enfants. Il est assis à 1 mètre du milieu. Où t’asseoir pour que la planche soit à plat ?', aide: 'Il est encore en bas ! Assieds-toi plus loin du milieu.', trop: 'Tu es tout en bas, et lui dans les nuages ! Rapproche-toi un peu.',
          histoire: 'Lui : 120 kilos à 1 mètre. Toi : 30 kilos à 4 mètres. C’est pareil ! L’éléphanteau est ravi : personne ne veut jamais jouer avec lui.' },
        { q: 'Toi, 30 kilos, à 4 mètres du milieu. Un grand de 60 kilos s’assoit de l’autre côté. À combien de mètres du milieu ?', bon: 2, unite: 'm', dessin: 1,
          aide: '30 × 4 = 120. Et 60 fois combien font 120 ?',
          histoire: 'Deux fois plus lourd, deux fois plus près. Le grand n’a plus besoin de faire semblant d’être léger.' },
        { q: 'Trois enfants de 25 kilos sont assis ensemble à 2 mètres du milieu. De l’autre côté, à 3 mètres, combien de kilos faut-il ?', bon: 50, unite: 'kg', dessin: 2,
          aide: 'Les trois enfants pèsent 75 kilos. 75 × 2 = 150. Et combien fois 3 font 150 ?',
          histoire: '50 kilos : un grand chien et son goûter. Un très, très grand goûter.' }] },
    { id: 'filet', groupe: 'Dans les jeux', lieu: 'Le filet', nom: 'Le secret des trois prises', signe: 'Le renard veut grimper dans les cordes. Combien de pattes peut-il lâcher à la fois ?', bouton: 'Grimper avec lui', formule: 'trois prises tiennent, une seule bouge', sert: 'Les grimpeurs et les pompiers sur une échelle font pareil : trois appuis, toujours.', vrai: 'Sur un vrai filet, avec un grand à côté, grimpe en disant tout haut : « main, pied, main, pied ».',
      petit: { q: 'Le renard grimpe au filet. Comment tient-il bien ?', choix: [['renardTombe', 'Sans les mains'], ['renardTient', 'Avec ses pattes']], bon: 1, aide: 'Oh ! Il ne se tient plus, il va tomber.', histoire: 'Oui ! Il garde bien ses pattes sur les cordes.', vrai: 'Quand tu grimpes, tiens bien la corde avant de bouger un pied.' },
      cp: { q: 'Le renard a 4 pattes sur le filet. Il en lâche 1. Combien de pattes tiennent encore ?', objets: ['patte', 'xooo'], choix: [2, 3, 4], bon: 3, aide: 'La patte pâle a lâché. Compte les autres.', histoire: 'Trois pattes tiennent, et la quatrième cherche plus haut.', formule: '4 − 1 = 3' },
      ce2: { q: 'Le filet a 3 cordes. Il y a 6 nœuds sur chaque corde. Combien de nœuds en tout ?', bon: 18, unite: 'nœuds', aide: '6 et 6 font 12. Ajoute encore 6.', histoire: 'Un filet, c’est des cordes et des nœuds. Sans les nœuds, tout part en spaghettis.', formule: '3 × 6 = 18' },
      niveaux: [
        { q: 'Le renard se tient avec 4 pattes. Combien peut-il en lâcher à la fois pour monter sans tomber ?', aide: 'Regarde ce qui lui arrive… Combien de pattes tenaient encore ?', deux: 'Il tourne comme une porte ! Deux prises ne suffisent pas.', trois: 'Boum, sur le derrière ! Les copeaux sont mous, mais son honneur a mal.',
          histoire: 'Trois prises tiennent, et la quatrième cherche plus haut. C’est lent, mais on arrive en haut. Et en haut, on est le roi !' },
        { q: 'Un filet a 5 cordes debout et 4 cordes couchées. Un nœud à chaque croisement. Combien de nœuds ?', bon: 20, unite: 'nœuds', dessin: 1, formule: 'croisements = cordes debout × cordes couchées', sert: 'Les carreaux d’un mur, les sièges d’une salle : des rangées, et on multiplie.', vrai: 'Compte les croisements d’un vrai filet, ou d’un grillage : d’abord une rangée, puis les rangées.',
          aide: 'Chaque corde couchée croise les 5 cordes debout. Il y en a 4 comme elle.',
          histoire: '20 nœuds, et le renard en a fait un vingt et unième. Avec sa queue. Sans faire exprès.' },
        { q: 'Pour aller en haut à droite, on monte 2 fois et on va 2 fois à droite, dans l’ordre que l’on veut. Combien de chemins différents ?', bon: 6, unite: 'chemins', dessin: 2, formule: 'pour compter les chemins, on les range', sert: 'Un livreur, un robot, un joueur d’échecs : tous cherchent parmi les chemins possibles.', vrai: 'Dessine un carré de 2 cases sur 2 et trace tous les chemins, chacun d’une couleur.',
          aide: 'Range-les : ceux qui commencent par monter, puis ceux qui commencent à droite. Il y en a autant des deux côtés.',
          histoire: 'Monter, monter, droite, droite. Ou monter, droite, monter, droite… Il y a 6 chemins, et le renard a pris le toboggan.' }] },
    { id: 'echiquier', groupe: 'Dans la cour de l’école', lieu: 'L’échiquier', nom: 'Le secret des miettes', signe: 'Un échiquier géant est peint sur la cour. Le renard y pose des miettes. Combien ?', bouton: 'Suivre les miettes', formule: 'à chaque case, on double', sert: 'Un secret répété à 2 amis, qui le répètent chacun à 2 autres : il fait vite le tour de l’école.', vrai: 'Plie une feuille en deux, encore et encore. Combien d’épaisseurs après chaque pli ?', lien: ['../jeu-echecs/', 'Jouer aux échecs'],
      petit: { q: 'Un jeu géant est peint par terre, avec des cases. Touche-le !', choix: [['damier', 'Les cases'], ['rayures', 'Les rayures']], bon: 0, aide: 'Ça, ce sont des rayures. Cherche les petits carrés.', histoire: 'Oui ! Une case claire, une case foncée, une case claire…', vrai: 'Pose des cubes de deux couleurs : l’un, puis l’autre, et ça recommence.' },
      cp: { q: 'Voici 2 rangées de 8 cases. Combien de cases en tout ?', objets: ['damier', 8, 8], dessous: 2, choix: [14, 16, 18], bon: 16, aide: '8 et 2 font 10. Il en reste 6.', histoire: 'Deux rangées : c’est la place des pièces d’un seul joueur, au début d’une partie d’échecs.', formule: '8 + 8 = 16' },
      ce2: { q: '2 rangées de l’échiquier font 16 cases. Combien de cases pour 4 rangées ?', bon: 32, unite: 'cases', aide: '4 rangées, c’est deux fois 2 rangées. Double 16.', histoire: 'C’est la moitié de l’échiquier. Le renard a balayé cette moitié. L’autre, c’est pour toi.', formule: '16 × 2 = 32' },
      niveaux: [
        { q: 'Une miette sur la première case, puis le double à chaque case. Touche le bouton pour poser la suite.', suite: 'Combien de miettes sur la case 5 ?', bon: 16, choix: [10, 12, 16], unite: 'miettes', aide: 'Regarde la case 4 : 8 miettes. Sur la suivante, il en faut deux fois plus.',
          histoire: '1, 2, 4, 8, 16… Ça commence tout petit. Les pigeons, eux, ont déjà compris : ils arrivent.' },
        { q: 'L’échiquier a 8 rangées de 8 cases. Combien de cases en tout ?', bon: 64, unite: 'cases', dessin: 1, formule: 'cases = rangées × cases par rangée', sert: 'Un vrai jeu d’échecs a les mêmes 64 cases, en plus petit.', vrai: 'Cherche un carrelage : compte une rangée, puis les rangées. Combien de carreaux ?',
          aide: '4 rangées font 32 cases. Et 8 rangées ?',
          histoire: 'Vu d’un avion, on voit très bien cet échiquier. On n’a pas vu les pièces : le renard jure qu’il ne les a pas mangées.' },
        { q: 'Case 5 : 16 miettes. Continue à doubler. Combien de miettes sur la case 10 ?', bon: 512, unite: 'miettes', dessin: 2,
          aide: 'Case 6 : 32. Case 7 : 64. Case 8 : 128. Encore deux fois.',
          histoire: 'Sur la case 64, il faudrait plus de grains que tout le blé récolté dans le monde en une année. Les pigeons ont pris rendez-vous.' }] },
    { id: 'toits', groupe: 'Sur la promenade', lieu: 'Le toit caché', nom: 'Le secret des toits', signe: 'Il y a quelque chose sur ce toit. D’en bas, on ne voit rien. Et si on devenait un oiseau ?', bouton: 'S’envoler', formule: 'pour bien voir, on change de place', sert: 'Une carte, c’est exactement cela : le monde vu par un oiseau.', vrai: 'Cherche ta maison ou ton école sur une photo prise d’avion, avec un grand. Qu’y a-t-il sur le toit ?',
      petit: { q: 'Sur le toit, qu’est-ce qui attrape la lumière du soleil ?', choix: [['parapluie', 'Le parapluie'], ['panneau', 'Le panneau bleu']], bon: 1, aide: 'Le parapluie, c’est pour la pluie ! Cherche le panneau.', histoire: 'Oui ! Le panneau attrape le soleil, et il allume des lampes.', vrai: 'Dehors, lève la tête. Vois-tu des panneaux bleus sur un toit ?' },
      cp: { q: 'Il y a 3 rangées de 4 panneaux. Combien de panneaux en tout ?', objets: ['panneau', 4, 4, 4], dessous: 2, choix: [8, 11, 12], bon: 12, aide: '4 et 4 font 8. Ajoute encore 4.', histoire: 'Ces panneaux prennent la lumière du soleil et fabriquent du courant.', formule: '4 + 4 + 4 = 12' },
      ce2: { q: 'Imagine 4 carrés de panneaux, avec 25 panneaux dans chacun. Combien de panneaux en tout ?', bon: 100, unite: 'panneaux', aide: '25 et 25 font 50. Et 50 et 50 ?', histoire: 'Des plantes poussent autour des panneaux. Le renard voulait y planter des frites.', formule: '4 × 25 = 100' },
      niveaux: [
        { q: 'D’en bas, un mur. Monte ! Que cache ce toit ?', suite: 'Combien de grands carrés bleus sur ce bâtiment ?', bon: 4, choix: [2, 4, 7], unite: 'carrés', aide: 'Monte encore, puis compte seulement ceux de ce bâtiment.',
          histoire: 'Ce sont des panneaux solaires : ils fabriquent du courant avec la lumière. Tout autour, des plantes basses poussent sur le toit.' },
        { q: 'Un carré de panneaux a 6 rangées de 10 panneaux. Combien de panneaux ?', bon: 60, unite: 'panneaux', dessin: 1, formule: 'tout = rangées × panneaux par rangée', sert: 'On compte de la même façon les sièges, les carreaux et les œufs dans leur boîte.', vrai: 'Cherche des panneaux solaires sur les toits de ta rue. Combien de rangées ?',
          aide: '10, 20, 30… Compte une rangée de 10 à la fois, 6 fois.',
          histoire: 'Les panneaux aiment le soleil. Les nuages, moins. Le renard, lui, fait la sieste dessous.' },
        { q: '70 kilowatts de panneaux étaient prévus sur le toit de la piscine. Une bouilloire en demande 2. Combien de bouilloires à la fois, en plein soleil ?', bon: 35, unite: 'bouilloires', dessin: 2, formule: 'combien de fois = tout ÷ un', sert: 'Avant de brancher un appareil, on regarde combien il demande.', vrai: 'Avec un grand, cherche le nombre écrit devant la lettre W sous une bouilloire ou une lampe.',
          aide: '2 bouilloires font 4 kilowatts, 10 bouilloires font 20. Et pour 70 ?',
          histoire: '35 bouilloires : assez de tisane pour toute la piscine. Mais on préfère nager dans l’eau.' }] },
    { id: 'plan', groupe: 'Sur la promenade', lieu: 'Le grand plan', nom: 'Le secret du plan', signe: 'Un grand plan du campus. Le renard s’est perdu, avec un ballon. Où est-il ?', bouton: 'Lire le plan', formule: 'un plan : le même endroit, vu de tout en haut', sert: 'Avec un plan, un grand endroit inconnu devient un endroit que l’on connaît.', vrai: 'Dessine le chemin de ta chambre à la cuisine, vu de tout en haut. Un ami peut-il le suivre ?',
      petit: { q: 'Le renard a perdu son ballon. Par quel chemin le trouve-t-il ?', choix: [['cheminBallon', 'Ce chemin'], ['cheminMur', 'Ce chemin-là']], bon: 0, aide: 'Oh ! Ce chemin s’arrête devant un mur.', histoire: 'Oui ! Il suit le chemin, et voilà son ballon.', vrai: 'Cache un jouet, et dis à un grand par où passer.' },
      cp: { q: 'Le ballon est à 6 cases. Le renard a déjà avancé de 2 cases. Combien de cases reste-t-il ?', objets: ['case', 'xxoooo'], choix: [3, 4, 5], bon: 4, aide: 'Les cases pâles sont déjà faites. Compte les autres.', histoire: 'Le renard avance sur le plan avec une patte. C’est moins fatigant.', formule: '6 − 2 = 4' },
      ce2: { q: 'Sur ce plan, 1 centimètre vaut 20 mètres. Le ballon est à 3 centimètres. Combien de mètres en vrai ?', bon: 60, unite: 'm', aide: '20 et 20 font 40. Ajoute encore 20.', histoire: 'Le renard a mesuré avec sa queue. Il a trouvé : « loin ».', formule: '3 × 20 = 60' },
      niveaux: [
        { q: 'Regarde autour du renard. À quel numéro est-il sur le plan ?', bon: 2, choix: [1, 2, 3, 4], unite: '', aide: 'Cherche quelque chose de facile à reconnaître : le grand terrain rouge.',
          histoire: 'Bravo ! Le renard tenait le plan à l’envers. Il cherchait la promenade dans le ciel.' },
        { q: 'Sur ce plan, 1 centimètre veut dire 20 mètres. La grande cour est à 7 centimètres d’ici. Combien de mètres en vrai ?', bon: 140, unite: 'm', dessin: 1, formule: 'vraie distance = distance sur le plan × l’échelle', sert: 'Avant une promenade, on sait si elle sera courte ou longue.', vrai: 'Sur une carte, cherche la petite règle qui dit combien de mètres fait 1 centimètre.',
          aide: '1 centimètre : 20 mètres. 2 centimètres : 40 mètres. Continue jusqu’à 7.',
          histoire: 'Sur le plan, le renard y va en une seconde, avec un doigt. En vrai, il demande déjà quand on arrive.' },
        { q: 'La promenade fait environ 260 mètres. Un pas fait 50 centimètres. Combien de pas d’un bout à l’autre ?', bon: 520, unite: 'pas', dessin: 2, formule: 'nombre de pas = distance ÷ longueur d’un pas', sert: 'Compter ses pas, c’est la plus vieille façon de mesurer un chemin.', vrai: 'Mesure dix de tes pas avec un mètre, puis compte tes pas jusqu’au coin de la rue, avec un grand.',
          aide: 'Il faut 2 pas pour faire 1 mètre. Alors, pour 260 mètres ?',
          histoire: '520 pas pour toi. Pour une fourmi, une semaine de vacances.' }] },
    { id: 'spectacle', groupe: 'Au théâtre', lieu: 'Le théâtre', nom: 'Le secret des coulisses', signe: 'Le centre culturel Kinneksbond a une vraie salle de spectacle. Et si c’était à toi de tout préparer ?', bouton: 'Passer derrière le rideau', formule: 'en secret d’abord, puis le noir, puis le rideau', sert: 'La magie du théâtre, c’est de cacher le travail. Le public ne voit que le résultat.', vrai: 'Monte un spectacle avec un drap, une lampe et une peluche. Qui prépare le décor ? Qui ouvre le rideau ?', lien: ['../jeu-coulisses/', 'Les coulisses'],
      petit: { q: 'Le spectacle commence ! Que fait le rideau ?', choix: [['rideauFerme', 'Il se ferme'], ['rideauOuvert', 'Il s’ouvre']], bon: 1, aide: 'Si le rideau est fermé, on ne voit rien.', histoire: 'Oui, il s’ouvre ! Chut… les acteurs arrivent.', vrai: 'Fais un rideau avec une couverture, et salue ton public !' },
      cp: { q: '8 enfants sont assis au premier rang, et 6 au deuxième rang. Combien d’enfants en tout ?', objets: ['enfant', 8, 6], choix: [13, 14, 15], bon: 14, aide: '8 et 2 font 10. Il en reste 4.', histoire: 'Chut, le spectacle commence. Le renard a pris deux places : une pour sa queue.', formule: '8 + 6 = 14' },
      ce2: { q: 'La salle a 480 places. 400 personnes sont assises. Combien de places sont encore libres ?', bon: 80, unite: 'places', aide: 'Enlève 4 centaines à 480.', histoire: 'Les 480 places, c’est vrai. Un jour, ce sera peut-être ton spectacle, et il n’en restera aucune de libre !', formule: '480 − 400 = 80' },
      niveaux: [
        { q: 'Ce soir : « Le renard et la lune ». Le public est là. À toi de lancer le spectacle, dans le bon ordre !', aide: 'Que doit-on cacher au public ? Fais-le en premier.',
          decor: 'Oups ! Le public voit la scène vide, et le renard en pyjama qui cherche la lune. Vite, le rideau !', nuit: 'La salle est encore toute claire. Les gens regardent leurs chaussettes !', rideau: 'La lune brille… derrière le rideau. Personne ne la voit !',
          histoire: 'Le décor descend en secret. La salle devient noire. Le rideau s’ouvre. La lune s’allume. Et tout le monde fait : « Ooooh ! »' },
        { q: 'Et si un décor de 80 kilos pendait au bout d’une corde ? De l’autre côté, on met des poids de 10 kilos. Combien de poids pour qu’il tienne en équilibre ?', bon: 8, unite: 'poids', dessin: 1, formule: 'le poids d’un côté = le poids de l’autre', sert: 'Un ascenseur aussi a un contrepoids : le moteur a beaucoup moins à tirer.', vrai: 'Passe une ficelle sur une poignée de porte, avec un sac à chaque bout. Quand est-ce que rien ne bouge ?',
          aide: '10, 20, 30… Combien de fois 10 pour arriver à 80 ?',
          histoire: 'Dans beaucoup de théâtres, une seule personne fait descendre une forêt entière, avec un contrepoids. Comment est-ce ici ? Il faudrait le demander !' },
        { q: 'La salle du Kinneksbond a 480 places. Et si elles étaient rangées par 20 ? Combien de rangées ?', bon: 24, unite: 'rangées', dessin: 2, formule: 'nombre de rangées = places ÷ places par rangée', sert: 'Pour préparer une fête, on calcule pareil les tables et les chaises.', vrai: 'Dans une vraie salle, compte les sièges d’une rangée, puis les rangées. Combien de places ?',
          aide: '20 rangées de 20, cela fait 400. Il reste 80 places à ranger.',
          histoire: '480 places, une scène, et une fosse pour l’orchestre : tout cela est vrai. Le renard, lui, a dormi au premier rang.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
