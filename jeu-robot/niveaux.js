/* Le robot explorateur : les niveaux et la règle du jeu.
 * Ce fichier sert à la page (window.Robot) et au script de vérification (node verifier.js).
 *
 * Grille : « . » sol, « # » rocher, « o » trou, « * » cristal à ramasser, « B » la fusée (l'arrivée),
 *          « ^ > v < » départ du robot et sa direction.
 * Blocs  : A avancer, G tourner à gauche, D tourner à droite, P ramasser,
 *          R répéter n fois, S « si obstacle » (rocher, trou ou bord de l'île juste devant), F appeler la fonction.
 *          T « tant que la voie est libre » (il recommence sa boîte tant qu'il n'y a pas d'obstacle devant ; grandes missions).
 * Écriture courte d'un programme : « 3(AP) » répète 3 fois avancer-ramasser ; « ?(D) » tourne à droite si obstacle ; « T(A) » avance tant que la voie est libre ; « F ».
 * max    : nombre de blocs disponibles (ceux de la fonction comptent). À 7 ans, c'est lui qui oblige à trouver la boucle.
 * bogue  : un programme faux, déjà posé, à réparer.
 * Rien ne doit être caché à l'écran : la fusée est haute, on ne met ni cristal, ni départ, ni chemin juste derrière elle
 *          (la case x-1, y-1) ; verifier.js le contrôle avec les formes ci-dessous.
 * D'une partie à l'autre, la même mission est montrée tournée, en miroir, ou sur une île voisine : voir « variantes ».
 * Gagné dès que tous les cristaux sont ramassés et que le robot est sur la fusée (s'il y en a une).
 */
(function (racine) {
  'use strict';

  var DIRS = [[0, -1], [1, 0], [0, 1], [-1, 0]];          // nord, est, sud, ouest
  var DEPARTS = { '^': 0, '>': 1, 'v': 2, '<': 3 };

  // retenir : ce que la mission apprend, dit en une phrase sur le carton « bravo » (et à voix haute à 4 ans).
  // piste   : à 7 ans, le premier indice : il dit où regarder ; « aide », au deuxième appui, donne presque la solution.
  // autres  : d'autres îles pour la même leçon (la distance ou le nombre de cristaux change) ; le jeu en tire une au hasard.
  // astuce  : il existe un programme encore plus court que la solution, mais tordu ; le jeu ne dit donc pas
  //           « impossible de faire plus court » (outils/plus-court.js le vérifie, dans un sens comme dans l'autre).
  var NIVEAUX = {
    4: [
      { g: ['...', '>.B', '...'], cmd: 'A', max: 3, sol: 'AA', titre: 'Va à la fusée',
        dit: 'Boulon veut aller à sa fusée. Touche deux fois la flèche, puis touche le gros bouton vert.',
        retenir: 'Une flèche, c’est un pas : Boulon avance d’une case.' },
      { g: ['....', '>..B', '....'], cmd: 'A', max: 4, sol: 'AAA', titre: 'Plus loin',
        autres: [{ g: ['.....', '>...B', '.....'], max: 5, sol: 'AAAA' }],
        dit: 'La fusée est plus loin. Combien de flèches faut-il ? Compte les cases.',
        retenir: 'Tu as compté les cases : une flèche pour chaque case.' },
      { g: ['...', '>.*', '...'], cmd: 'AP', max: 4, sol: 'AAP', titre: 'Le cristal',
        autres: [{ g: ['....', '>..*', '....'], max: 5, sol: 'AAAP' }],
        dit: 'Un cristal ! Avance jusqu’au cristal, puis ramasse-le avec le bloc cristal.',
        retenir: 'Pour ramasser, Boulon doit être sur la case du cristal.' },
      { g: ['...', '>*B', '...'], cmd: 'AP', max: 4, sol: 'APA', titre: 'Cristal et fusée',
        dit: 'Ramasse le cristal, puis va à la fusée.',
        retenir: 'L’ordre compte : avancer, ramasser, puis repartir.' },
      { g: ['....', '>*.*', '....'], cmd: 'AP', max: 6, sol: 'APAAP', titre: 'Deux cristaux',
        autres: [{ g: ['....', '>**.', '....'], max: 5, sol: 'APAP' }],
        dit: 'Il y a deux cristaux à ramasser.',
        retenir: 'Un programme, c’est une suite d’ordres, l’un après l’autre.' },
      { g: ['#B.', '>..', '...'], cmd: 'AG', max: 4, sol: 'AGA', titre: 'On tourne',
        dit: 'La fusée est sur le côté. Avance, puis tourne avec la flèche courbée.',
        retenir: 'Quand Boulon tourne, il reste sur sa case : il regarde ailleurs.' },
      { g: ['..v', '.#.', '.B.'], cmd: 'AD', max: 5, sol: 'AADA', titre: 'De l’autre côté',
        dit: 'Cette fois, il faut tourner de l’autre côté.',
        retenir: 'Il y a deux flèches pour tourner : une pour chaque côté.' },
      { g: ['..B', '.#.', '>..'], cmd: 'AGD', max: 6, sol: 'AAGAA', titre: 'Le rocher',
        dit: 'Attention au rocher ! Trouve le chemin jusqu’à la fusée.',
        retenir: 'Avant de poser les blocs, suis le chemin avec ton doigt.' },
      { g: ['..v', '.#.', '.B*'], cmd: 'AGDP', max: 6, sol: 'AAPDA', titre: 'Cristal au coin',
        dit: 'Ramasse le cristal, puis tourne vers la fusée.',
        retenir: 'Boulon tourne de son côté à lui : mets-toi à sa place.' },
      { g: ['..v', '..o', '.B.'], cmd: 'AGD', max: 6, sol: 'DAGAA', titre: 'Le trou',
        dit: 'Attention au trou ! Il faut passer à côté.',
        retenir: 'Quand le chemin est coupé, on fait un détour.' },
      { g: ['*.B', '^#.', '...'], cmd: 'AGDP', max: 6, sol: 'APDAA', titre: 'Tout droit d’abord',
        dit: 'Le cristal est juste devant. Ensuite, direction la fusée !',
        retenir: 'Chaque bloc fait une seule chose : avancer, tourner ou ramasser.' },
      { g: ['*.B', '.#.', '^..'], cmd: 'AGDP', max: 6, sol: 'AAPDAA', titre: 'La grande mission',
        dit: 'Dernière mission ! Le cristal est tout au bout, et la fusée juste après.',
        retenir: 'Tu sais écrire un programme : les bons ordres, dans le bon ordre.' }
    ],
    7: [
      { g: ['..v', '.*.', 'B.#'], cmd: 'AGDP', max: 8, sol: 'ADAPAGA', titre: 'Premier programme',
        mot: 'Ramasse le cristal, puis rejoins la fusée. Pose tes blocs dans l’ordre, puis appuie sur Partir.',
        aide: 'Boulon tourne sur place : « à droite » et « à gauche », c’est de son point de vue à lui.',
        retenir: 'Un programme est une séquence : Boulon exécute les blocs un par un, dans l’ordre.' },
      { g: ['..#....', '>.....B', '....#..'], cmd: 'AGDPR', max: 2, sol: '6(A)', titre: 'La boucle',
        autres: [{ g: ['..#...', '>....B', '....#.'], sol: '5(A)' }, { g: ['..#.....', '>......B', '.....#..'], sol: '7(A)' }],
        mot: 'La fusée est loin et tu n’as que 2 blocs. Essaie le bloc « répète » !',
        aide: 'Mets « avance » dans la boîte « répète », puis règle le nombre de fois avec + et −. Pour continuer après la boîte, touche la case « + » en pointillé.',
        retenir: 'Une boucle répète les mêmes blocs plusieurs fois : le programme est plus court.' },
      { g: ['.#...', '>****', '...#.'], cmd: 'AGDPR', max: 4, sol: '4(AP)', titre: 'La moisson',
        autres: [{ g: ['.#....', '>*****', '....#.'], sol: '5(AP)' }, { g: ['.#..', '>***', '..#.'], sol: '3(AP)' }],
        mot: 'Avance, ramasse, avance, ramasse… Qu’est-ce qui se répète ?',
        aide: 'Une boîte « répète » peut contenir deux blocs : avance, puis ramasse.',
        retenir: 'Pour écrire une boucle, cherche d’abord le motif qui revient.' },
      { g: ['..#B', '.#..', '#...', '>..#'], cmd: 'AGDPR', max: 5, sol: '3(AGAD)', titre: 'L’escalier',
        mot: 'Un escalier : c’est la même marche, trois fois.',
        piste: 'Monte une seule marche avec ton doigt : quels blocs faut-il ? Répète-les ensuite.',
        aide: 'Une marche : avance, à gauche, avance, à droite. Répète-la.',
        retenir: 'Une boucle peut répéter un motif de plusieurs blocs.' },
      { g: ['......', '>..*.B', '......'], cmd: 'AGDPR', max: 5, sol: '3(A)P2(A)', bogue: '2(A)P2(A)', astuce: true, titre: 'Chasse au bogue',
        mot: 'Ce programme a un bogue : Boulon rate le cristal. Regarde-le partir, puis répare (tu n’as que 5 blocs).',
        piste: 'Boulon ramasse une case trop tôt. Regarde le nombre de la première boucle.',
        aide: 'Boulon ramasse une case trop tôt. Change le nombre de la première boucle.',
        retenir: 'Un bogue (ou « bug ») est une erreur dans un programme. Pour le trouver, on regarde le programme s’exécuter pas à pas.' },
      { g: ['>.*', '.o.', '*.*'], cmd: 'AGDPR', max: 5, sol: '3(AAPD)', titre: 'Le tour du trou',
        mot: 'Trois cristaux autour du trou. Trouve ce qui se répète sur chaque côté.',
        piste: 'Fais un seul côté du tour : il finit quand Boulon regarde vers le côté suivant.',
        aide: 'Un côté : avance, avance, ramasse, à droite.',
        retenir: 'Le même motif sert pour chaque côté : on l’écrit une fois, la boucle fait le reste.' },
      { g: ['>...', '###.', 'B...'], cmd: 'AGDPRS', max: 4, sol: '8(?(D)A)', titre: 'Si obstacle',
        mot: 'Nouveau bloc : « si obstacle ». Boulon regarde devant lui : rocher, trou ou vide ? Si oui, il fait ce qu’il y a dans la boîte.',
        piste: 'À chaque case, Boulon se demande : « Y a-t-il un obstacle devant ? » Si oui, il tourne. Ensuite, il avance.',
        aide: 'Dans « répète » : d’abord « si obstacle » avec « à droite » dedans, puis « avance ». Répète 8 fois.',
        retenir: 'Une condition : les blocs de la boîte « si » ne s’exécutent que si la réponse est oui.' },
      { g: ['##v', '**.', '.#.', '..*'], cmd: 'AGDPRS', max: 5, sol: '8(?(D)AP)', titre: 'Le grand virage',
        mot: 'Les virages ne sont pas à la même distance. Laisse Boulon décider tout seul quand tourner !',
        piste: 'C’est comme la mission d’avant, avec des cristaux en plus. Où placer « ramasse » ?',
        aide: 'Ramasser sur une case vide ne gêne pas : mets « ramasse » dans la boucle, après « avance ».',
        retenir: 'Grâce à la condition, Boulon s’adapte : le même programme marche sur des chemins différents.' },
      { g: ['..*.*', '.#...', '>.*.#'], cmd: 'AGDPF', max: 8, sol: 'FGFDF', fn: 'AAP', titre: 'Ma fonction',
        mot: 'Nouveau : la fonction. Range dedans les blocs qui reviennent souvent, puis appelle-la avec le bloc étoile.',
        piste: 'Regarde le chemin jusqu’au premier cristal. Les mêmes blocs servent pour le deuxième et le troisième !',
        aide: 'Dans la fonction : avance, avance, ramasse. Dans le programme : étoile, à gauche, étoile, à droite, étoile.',
        retenir: 'Une fonction est un petit programme rangé à part : on l’écrit une fois, on l’appelle autant de fois qu’on veut.' },
      { g: ['..#v', '.#..', '#..#', 'B.#.'], cmd: 'AGDPR', max: 5, sol: '3(ADAG)', bogue: '3(ADAD)', titre: 'Le bogue de l’escalier',
        mot: 'Encore un bogue ! Boulon se cogne. Trouve le bloc qui ne va pas et remplace-le.',
        piste: 'Une marche, c’est tourner d’un côté, puis de l’autre. Regarde les deux virages du programme.',
        aide: 'Touche le mauvais bloc pour l’enlever, puis touche le bon bloc : il prend sa place.',
        retenir: 'Déboguer, c’est trouver le bloc fautif et le corriger, sans tout refaire.' },
      { g: ['*...*', '.ooo.', '.o#o.', '.ooo.', '^...*'], cmd: 'AGDPR', max: 5, sol: '3(4(A)PD)', titre: 'Défi : boucle dans la boucle',
        mot: 'Le tour est grand et tu n’as que 5 blocs. Une boîte « répète » peut en contenir une autre…',
        piste: 'La petite boucle fait avancer Boulon jusqu’au coin. La grande recommence pour chaque côté.',
        aide: 'Grande boucle 3 fois : [ petite boucle 4 fois : avance ], ramasse, à droite.',
        retenir: 'Une boucle dans une boucle : on dit des boucles imbriquées.' },
      { g: ['*..', '.#.', '*.*', '##.', '>.*'], cmd: 'AGDPRF', max: 9, sol: '2(FG)FDF', fn: '2(A)P', astuce: true, titre: 'Défi : la grande expédition',
        mot: 'Dernière mission : quatre cristaux et seulement 9 blocs. Sers-toi d’une fonction… et d’une boucle.',
        piste: 'Entre deux cristaux, Boulon fait toujours la même chose : range-la dans la fonction.',
        aide: 'Fonction : répète 2 fois avance, puis ramasse. Programme : répète 2 fois [étoile, à gauche], puis étoile, à droite, étoile.',
        retenir: 'Séquence, boucle, condition, fonction : avec ces quatre idées, on écrit déjà de vrais programmes.' }
    ]
  };
  // L'ordre du jeu, du plus simple au plus difficile. « memo » garde la place d'origine : la sauvegarde s'en sert, une réussite déjà notée reste donc la bonne.
  // 4 ans : le détour à deux virages après les missions à un seul virage. 7 ans : les deux bogues juste après la notion qu'ils réparent.
  var ORDRE = { 4: [0, 1, 2, 3, 4, 5, 6, 7, 8, 10, 9, 11], 7: [0, 1, 2, 4, 3, 9, 5, 6, 7, 8, 10, 11] };
  [4, 7].forEach(function (age) { NIVEAUX[age].forEach(function (n, i) { n.memo = i; }); NIVEAUX[age] = ORDRE[age].map(function (i) { return NIVEAUX[age][i]; }); });
  // Les grandes missions, de 9 à 12 ans : elles prolongent la liste des 7 ans, pour un joueur dont l'âge (ou les réussites) s'y prête.
  // La notion nouvelle est la boucle « tant que », qui regarde le monde au lieu de compter. Chaque île a été prouvée par outils/plus-court.js.
  var GRANDES = [
    { g: ['.*..', '...o', '..*#', '.o..', '...*', '....', '##.^'], cmd: 'AGDPR', max: 7, sol: '3(2(A)PGAD)', titre: 'Les grandes marches',
      autres: [{ g: ['v..#', '..#.', '*..#', '....', '#*.o', '....', '.o*.'] }, { g: ['.v...', '#...#', '.*...', '...o.', 'o.*..', '#.#..', '.o.*.'] }],
      mot: 'Encore un escalier, mais ses marches sont plus hautes. Trouve le motif, puis mets une boucle dans l’autre.',
      piste: 'Monte une seule marche avec ton doigt : deux cases tout droit, un cristal, puis un pas de côté.',
      aide: 'Dans la grande boucle : [ petite boucle 2 fois : avance ], ramasse, à gauche, avance, à droite.',
      retenir: 'Une boucle peut contenir une autre boucle et d’autres blocs à côté.' },
    { g: ['#....', '.#.##', '>...*', '.#...', '*...*'], cmd: 'AGDPR', max: 9, sol: '2(4(A)PD2(A)PD)', astuce: true, titre: 'Le tour du lac',
      mot: 'Les côtés du lac n’ont pas tous la même longueur : un long, un court, un long… Neuf blocs suffisent.',
      piste: 'Un long côté, puis un court : voilà ce qui se répète.',
      aide: 'Grande boucle 2 fois : [ 4 fois avance ], ramasse, à droite, [ 2 fois avance ], ramasse, à droite.',
      retenir: 'Quand deux choses alternent, on les met toutes les deux dans la boucle.' },
    { g: ['>.*..*', '.....*', '##..o.', '.....*', '.#...#'], cmd: 'AGDPT', max: 7, sol: 'T(AP)DT(AP)', astuce: true, titre: 'Tant que c’est libre',
      mot: 'Nouveau bloc : « tant que libre ». Boulon recommence la boîte tant que rien ne bloque sa route. Plus besoin de compter les cases !',
      piste: 'Remplis la boîte « tant que libre » avec avance et ramasse. Boulon s’arrêtera tout seul au bord de l’île.',
      aide: 'Tant que libre : avance, ramasse. Puis à droite. Puis encore : tant que libre, avance, ramasse.',
      retenir: 'La boucle « tant que » ne compte pas : elle regarde le monde et s’arrête quand la réponse change.' },
    { g: ['B#..v', '*o...', '*..#.', '....*', '...oo'], cmd: 'AGDPRT', max: 5, sol: '4(T(AP)D)', titre: 'Le colimaçon',
      autres: [{ g: ['.**<*', '...#.', '...#.', '..#..', '...#B'] }, { g: ['.#.#.*', '.....*', '..o...', '.o....', 'B...*^'] }],
      mot: 'Les quatre côtés ont des longueurs différentes, et tu n’as que 5 blocs. « Répète » et « tant que libre » vont bien ensemble !',
      piste: 'Un côté, c’est toujours pareil : Boulon va jusqu’au bout, puis il tourne.',
      aide: 'Répète 4 fois : [ tant que libre : avance, ramasse ], puis à droite.',
      retenir: 'On choisit « répète » quand on sait combien de fois, « tant que » quand on ne le sait pas.' },
    { g: ['o..*..', 'v....#', '....o.', '.....#', '*..*#.'], cmd: 'AGDPRT', max: 5, sol: '3(T(A)PG)', bogue: '3(T(A)PD)', titre: 'Le bogue du virage',
      autres: [{ g: ['.#*.*', '.#.#.', 'o..o.', '..o#.', 'o#>.*'] }, { g: ['*..<#', '....#', '...#.', '....#', '*...*'] }],
      mot: 'Un bogue s’est glissé dans ce programme. Lance-le, regarde le premier virage, puis répare.',
      piste: 'La boucle est bonne. Regarde de quel côté Boulon devrait tourner après le premier cristal.',
      aide: 'Enlève « à droite » et mets « à gauche » à la même place, dans la grande boîte.',
      retenir: 'Une erreur dans une boucle se répète à chaque tour : il suffit de la corriger une fois.' },
    { g: ['.*.*.v', '......', '##.*.*', '......'], cmd: 'AGDPRF', max: 9, sol: '2(FD)2(FG)', fn: '2(A)P', astuce: true, titre: 'Deux fois à droite, deux fois à gauche',
      mot: 'Quatre cristaux, toujours à deux cases du précédent. Une fonction et deux boucles : 9 blocs en tout.',
      piste: 'Dans la fonction, mets ce qui mène d’un cristal au suivant, sans le virage.',
      aide: 'Fonction : 2 fois avance, puis ramasse. Programme : 2 fois [ étoile, à droite ], puis 2 fois [ étoile, à gauche ].',
      retenir: 'Une fonction rend le programme plus facile à lire : on voit d’un coup d’œil ce qui change.' },
    { g: ['....##', '.###..', '...#>*', 'o*....', '**.#o#'], cmd: 'AGDPTS', max: 5, sol: 'T(AP?(D))', titre: 'Le couloir',
      autres: [{ g: ['..#o.', '#..*.', '*#*<.', '*.o..', '.....'] }, { g: ['..**.*', '*.##.#', '......', '.#....', '...<..'] }],
      mot: 'Ce couloir tourne sans prévenir, et tu n’as que 5 blocs. Écris un programme qui marche pour tous les couloirs qui tournent à droite.',
      piste: 'À chaque case : avancer, ramasser, puis regarder s’il faut tourner. Et on continue tant que la voie est libre.',
      aide: 'Tant que libre : avance, ramasse, puis « si obstacle » avec « à droite » dedans.',
      retenir: 'Ce programme ne connaît pas le chemin : il le découvre. C’est ainsi que roulent les vrais robots.' },
    { g: ['.o...*', '.*...*', '...o..', '.^.##.', '.o.#..'], cmd: 'AGDPTF', max: 8, sol: 'FDFGF', fn: 'T(A)P', bogue: 'FDFGF', bogueFn: 'PT(A)', titre: 'Le bogue de la fonction',
      autres: [{ g: ['*..*..', '#o....', 'o....o', 'o#o*.<', 'o.....'] }],
      mot: 'Le programme est juste, mais sa fonction a un bogue : Boulon ramasse trop tôt. Trois cristaux à récupérer.',
      piste: 'Ne touche pas au programme : regarde l’ordre des blocs dans la fonction.',
      aide: 'Dans la fonction, « ramasse » doit venir après la boîte « tant que libre », pas avant.',
      retenir: 'Quand on répare une fonction, on répare d’un seul coup tous les endroits qui l’appellent.' },
    { g: ['>**##.', '...#..', '#.*...', '....o.', '......', '....*B'], cmd: 'AGDPRT', max: 9, sol: '2(T(AP)DT(AP)G)', titre: 'Défi : l’escalier tordu',
      mot: 'Aucune marche n’a la même taille. Neuf blocs pour tout ramasser et rejoindre la fusée !',
      piste: 'Une marche : aller au bout, tourner à droite, aller au bout, tourner à gauche.',
      aide: 'Répète 2 fois : [ tant que libre : avance, ramasse ], à droite, [ tant que libre : avance, ramasse ], à gauche.',
      retenir: 'Un bon programme décrit la règle, pas les détails : il marche même quand les longueurs changent.' },
    { g: ['.#*.*.', 'o#....', '.**...', '.o^..#', '...o..', 'B#....'], cmd: 'AGDPTS', max: 8, sol: 'T(AP?(D)?(GG))', titre: 'Défi : le labyrinthe',
      autres: [{ g: ['.#...*.', '#......', '#..#...', '...***.', '.....^#', 'Bo...o.'] }, { g: ['o..#.#B', '..#.o#.', '#.v..#.', '#......', '.**..**', '.....##'] }],
      mot: 'Le couloir tourne à droite ou à gauche, et tu n’as que 8 blocs. Écris le programme qui sort de tous les couloirs !',
      piste: 'S’il y a un obstacle, essaie à droite. Et si c’est encore bouché ? Un demi-tour, et Boulon regarde à gauche.',
      aide: 'Tant que libre : avance, ramasse, « si obstacle » : à droite, puis encore « si obstacle » : à gauche, à gauche.',
      retenir: 'Avancer, regarder, choisir, recommencer : avec cette idée, un robot trouve son chemin tout seul.' }
  ];
  GRANDES.forEach(function (n, i) { n.memo = NIVEAUX[7].length + i; });
  // L'âge habituel de chaque mission, qui ouvre la carte plus ou moins loin. Programmer s'apprend notion après notion :
  // on ne fait donc jamais sauter à un grand la mission qui présente « tant que libre » (la 15e).
  var AGES = { 4: [3.1, 3.4, 3.7, 4, 4.2, 4.4, 4.6, 4.8, 4.9, 5, 5.2, 5.4],
    7: [6.2, 6.5, 6.8, 7, 7.2, 7.4, 7.6, 7.8, 8, 8.2, 8.5, 8.8, 9.5, 10.5, 11.1, 11.2, 11.3, 11.4, 11.5, 11.6, 11.7, 11.8] };
  // La typographie française : une espace insécable avant ! ? : ; et à l'intérieur des guillemets.
  function typo(t) { return t.replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  [NIVEAUX[4], NIVEAUX[7], GRANDES].forEach(function (liste) { liste.forEach(function (n) { ['titre', 'dit', 'mot', 'piste', 'aide', 'retenir'].forEach(function (c) { if (n[c]) n[c] = typo(n[c]); }); }); });

  function lire(niv) {
    var cases = [], cristaux = [], depart = null, base = null;
    niv.g.forEach(function (ligne, y) {
      var r = [];
      for (var x = 0; x < ligne.length; x++) {
        var c = ligne[x];
        if (c in DEPARTS) { depart = { x: x, y: y, d: DEPARTS[c] }; c = '.'; }
        if (c === '*') cristaux.push({ x: x, y: y });
        if (c === 'B') base = { x: x, y: y };
        r.push(c);
      }
      cases.push(r);
    });
    return { l: niv.g[0].length, h: niv.g.length, cases: cases, cristaux: cristaux, depart: depart, base: base };
  }

  var numero = 0;
  function id() { return ++numero; }

  // « 3(AP)G?(D)F » -> arbre de blocs { id, t, n, c }
  function analyser(texte) {
    var i = 0; texte = texte || '';
    function suite() {
      var s = [];
      while (i < texte.length && texte[i] !== ')') {
        var c = texte[i];
        if (c >= '0' && c <= '9') {
          var n = '';
          while (texte[i] >= '0' && texte[i] <= '9') n += texte[i++];
          i++; var enf = suite(); i++;
          s.push({ id: id(), t: 'R', n: +n, c: enf });
        } else if (c === '?') {
          i += 2; var e = suite(); i++;
          s.push({ id: id(), t: 'S', c: e });
        } else if (c === 'T') {
          i += 2; var l = suite(); i++;
          s.push({ id: id(), t: 'T', c: l });
        } else { i++; s.push({ id: id(), t: c }); }
      }
      return s;
    }
    return suite();
  }
  function ecrire(s) {
    return s.map(function (n) { return n.t === 'R' ? n.n + '(' + ecrire(n.c) + ')' : n.t === 'S' ? '?(' + ecrire(n.c) + ')' : n.t === 'T' ? 'T(' + ecrire(n.c) + ')' : n.t; }).join('');
  }
  function compter(s) { return s.reduce(function (t, n) { return t + 1 + (n.c ? compter(n.c) : 0); }, 0); }

  function libre(m, x, y) { return x >= 0 && y >= 0 && x < m.l && y < m.h && m.cases[y][x] !== '#' && m.cases[y][x] !== 'o'; }

  // Déroule le programme et rend la liste des pas (pour l'animation) et la fin :
  // « gagne », « bute » (rocher), « vide » (trou ou bord), « cristaux » (il en reste), « base » (pas arrivé), « rien », « long ».
  function executer(m, main, fn, limite) {
    if (!m.cases) m = lire(m);
    var e = { x: m.depart.x, y: m.depart.y, d: m.depart.d };
    var pris = m.cristaux.map(function () { return false; }), reste = m.cristaux.length;
    var pas = [], fin = null;
    limite = limite || 400;
    function gagne() { return reste === 0 && (!m.base || (e.x === m.base.x && e.y === m.base.y)); }
    function note(n, via, type, plus) {
      var p = { n: n.id, via: via, type: type, x: e.x, y: e.y, d: e.d };
      if (plus) for (var k in plus) p[k] = plus[k];
      pas.push(p);
      if (pas.length >= limite && !fin) fin = 'long';
    }
    function faire(s, via, prof) {
      for (var i = 0; i < s.length && !fin; i++) {
        var n = s[i], nx = e.x + DIRS[e.d][0], ny = e.y + DIRS[e.d][1];
        if (n.t === 'A') {
          if (libre(m, nx, ny)) { e.x = nx; e.y = ny; note(n, via, 'A'); }
          else {
            var roc = nx >= 0 && ny >= 0 && nx < m.l && ny < m.h && m.cases[ny][nx] === '#';
            note(n, via, roc ? 'bute' : 'vide', { cx: nx, cy: ny }); fin = roc ? 'bute' : 'vide';
          }
        } else if (n.t === 'G') { e.d = (e.d + 3) % 4; note(n, via, 'G'); }
        else if (n.t === 'D') { e.d = (e.d + 1) % 4; note(n, via, 'D'); }
        else if (n.t === 'P') {
          var k = -1;
          m.cristaux.forEach(function (c, j) { if (!pris[j] && c.x === e.x && c.y === e.y) k = j; });
          if (k >= 0) { pris[k] = true; reste--; }
          note(n, via, 'P', { k: k });
        } else if (n.t === 'R') {
          for (var j = 0; j < n.n && !fin; j++) { note(n, via, 'R', { tour: j + 1 }); if (!fin) faire(n.c, via, prof); }
        } else if (n.t === 'S') {
          var bloque = !libre(m, nx, ny);
          note(n, via, 'S', { vrai: bloque, cx: nx, cy: ny });
          if (bloque && !fin) faire(n.c, via, prof);
        } else if (n.t === 'T') {
          for (var va = true; va && !fin;) {      // il regarde devant lui avant chaque tour, d'où qu'il soit alors
            nx = e.x + DIRS[e.d][0]; ny = e.y + DIRS[e.d][1]; va = libre(m, nx, ny);
            note(n, via, 'T', { vrai: va, cx: nx, cy: ny });
            if (va && !fin) faire(n.c, via, prof);
          }
        } else if (n.t === 'F') {
          if (prof < 1) { note(n, via, 'F'); if (!fin) faire(fn || [], n.id, prof + 1); }
        }
        if (!fin && gagne()) fin = 'gagne';
      }
    }
    faire(main, 0, 0);
    if (!fin) fin = !main.length ? 'rien' : reste > 0 ? 'cristaux' : 'base';
    return { fin: fin, pas: pas, etat: e, pris: pris, reste: reste };
  }

  // Le plus court programme sans boucle, ni « si », ni fonction (parcours en largeur). Rend sa longueur, ou -1.
  function plusCourt(m, cmd) {
    if (!m.cases) m = lire(m);
    cmd = cmd || 'AGDP';
    var tout = (1 << m.cristaux.length) - 1;
    function cle(s) { return s.x + ',' + s.y + ',' + s.d + ',' + s.m; }
    function fini(s) { return s.m === tout && (!m.base || (s.x === m.base.x && s.y === m.base.y)); }
    var d0 = { x: m.depart.x, y: m.depart.y, d: m.depart.d, m: 0, n: 0, p: '' }, file = [d0], vus = {};
    vus[cle(d0)] = 1;
    while (file.length) {
      var s = file.shift();
      if (fini(s)) return { n: s.n, p: s.p };
      var suivants = [];
      if (cmd.indexOf('A') >= 0) { var nx = s.x + DIRS[s.d][0], ny = s.y + DIRS[s.d][1]; if (libre(m, nx, ny)) suivants.push({ x: nx, y: ny, d: s.d, m: s.m, c: 'A' }); }
      if (cmd.indexOf('G') >= 0) suivants.push({ x: s.x, y: s.y, d: (s.d + 3) % 4, m: s.m, c: 'G' });
      if (cmd.indexOf('D') >= 0) suivants.push({ x: s.x, y: s.y, d: (s.d + 1) % 4, m: s.m, c: 'D' });
      if (cmd.indexOf('P') >= 0) m.cristaux.forEach(function (c, j) { if (c.x === s.x && c.y === s.y && !(s.m & (1 << j))) suivants.push({ x: s.x, y: s.y, d: s.d, m: s.m | (1 << j), c: 'P' }); });
      suivants.forEach(function (t) { t.n = s.n + 1; t.p = s.p + t.c; if (!vus[cle(t)]) { vus[cle(t)] = 1; file.push(t); } });
    }
    return { n: -1, p: '' };
  }

  // Ce que chaque chose occupe à l'écran, en largeurs de dalle autour du centre de sa case : [gauche, droite, haut, bas].
  // dessin.js s'en sert pour rendre translucide ce qui passerait devant Boulon ou un cristal ; verifier.js pour
  // prouver qu'aucune mission ne cache un cristal, le départ, le robot ou une case du chemin.
  var FORMES = {
    fusee: [[-0.25, 0.25, -0.4, 0.02], [-0.17, 0.17, -1.0, -0.4]],
    rocher: [[-0.33, 0.13, -0.47, 0.06], [0, 0.31, -0.16, 0.12]],
    cristal: [[-0.17, 0.17, -0.64, -0.08]],
    robot: [[-0.2, 0.2, -0.5, 0], [-0.25, 0.25, -0.97, -0.45]],
    coeur: [[-0.2, 0.05, -0.4, 0]],          // le cœur d'un rocher : ce qu'il faut en voir pour le reconnaître
    dalle: [[-0.12, 0.12, -0.06, 0.06]]
  };
  // L'objet posé en (ox, oy) est-il devant la cible posée en (cx, cy), et la recouvre-t-il ?
  function recouvre(type, ox, oy, cible, cx, cy) {
    if (ox + oy <= cx + cy + 0.01) return false;
    var dx = ((ox - oy) - (cx - cy)) / 2, dy = ((ox + oy) - (cx + cy)) / 4, M = 0.04;
    return FORMES[type].some(function (a) {
      return FORMES[cible].some(function (b) { return a[0] + dx < b[1] - M && b[0] < a[1] + dx - M && a[2] + dy < b[3] - M && b[2] < a[3] + dy - M; });
    });
  }
  // Ce qui cache la cible dans ce monde : la liste des rochers et de la fusée passés devant elle.
  function cachePar(m, cible, cx, cy) {
    var r = [];
    for (var y = 0; y < m.h; y++) for (var x = 0; x < m.l; x++) if (m.cases[y][x] === '#' && recouvre('rocher', x, y, cible, cx, cy)) r.push('rocher ' + x + ',' + y);
    if (m.base && recouvre('fusee', m.base.x, m.base.y, cible, cx, cy)) r.push('fusée');
    return r;
  }

  // Tout ce qui serait caché à l'écran dans cette mission (liste vide : tout se voit) : un cristal, le départ, Boulon
  // le long du chemin de la solution, une case de ce chemin, un trou, un rocher derrière la fusée.
  function caches(niv) {
    var m = lire(niv), res = executer(m, analyser(niv.sol), analyser(niv.fn || '')), r = [];
    m.cristaux.forEach(function (q) { cachePar(m, 'cristal', q.x, q.y).forEach(function (o) { r.push('cristal ' + q.x + ',' + q.y + ' derrière ' + o); }); });
    [{ x: m.depart.x, y: m.depart.y }].concat(res.pas).forEach(function (p) {
      cachePar(m, 'robot', p.x, p.y).forEach(function (o) { r.push('robot en ' + p.x + ',' + p.y + ' derrière ' + o); });
      cachePar(m, 'dalle', p.x, p.y).forEach(function (o) { r.push('case ' + p.x + ',' + p.y + ' derrière ' + o); });
    });
    m.cristaux.forEach(function (q) {      // un cristal posé juste devant le départ ou devant un autre cristal gêne aussi
      if (recouvre('cristal', q.x, q.y, 'robot', m.depart.x, m.depart.y)) r.push('départ derrière le cristal ' + q.x + ',' + q.y);
      m.cristaux.forEach(function (o) { if (recouvre('cristal', q.x, q.y, 'cristal', o.x, o.y)) r.push('cristal ' + o.x + ',' + o.y + ' derrière le cristal ' + q.x + ',' + q.y); });
    });
    for (var cy = 0; cy < m.h; cy++) for (var cx = 0; cx < m.l; cx++) {      // les dangers aussi doivent se voir : un trou entier, un rocher pas derrière la fusée
      if (m.cases[cy][cx] === 'o') cachePar(m, 'dalle', cx, cy).forEach(function (o) { r.push('trou ' + cx + ',' + cy + ' derrière ' + o); });
      if (m.cases[cy][cx] === '#' && m.base && recouvre('fusee', m.base.x, m.base.y, 'coeur', cx, cy)) r.push('rocher ' + cx + ',' + cy + ' derrière fusée');
    }
    return r.filter(function (c, k) { return r.indexOf(c) === k; });
  }

  // ---------- la variété : la même mission, vue autrement ----------
  // Une île tournée d'un quart de tour garde le même programme ; vue dans un miroir, « à gauche » et « à droite » s'échangent
  // (dans la solution, le bogue, les blocs proposés et les phrases). On ne garde que les vues où rien n'est caché.
  var TOURNE = { '^': '>', '>': 'v', 'v': '<', '<': '^' }, MIROIR = { '>': '<', '<': '>' };
  function quart(g) {      // un quart de tour dans le sens des aiguilles d'une montre
    var h = g.length, l = g[0].length, r = [];
    for (var y = 0; y < l; y++) { var ligne = ''; for (var x = 0; x < h; x++) { var c = g[h - 1 - x][y]; ligne += TOURNE[c] || c; } r.push(ligne); }
    return r;
  }
  function reflet(g) { return g.map(function (ligne) { return ligne.split('').reverse().map(function (c) { return MIROIR[c] || c; }).join(''); }); }
  function echange(t) { return (t || '').replace(/[GD]/g, function (c) { return c === 'G' ? 'D' : 'G'; }); }
  function echangeMots(t) { return t ? t.replace(/à (gauche|droite)/g, function (x, c) { return 'à ' + (c === 'gauche' ? 'droite' : 'gauche'); }) : t; }
  function vue(niv, plan, k, miroir) {
    var v = {}, c, g = plan.g, q;
    for (c in niv) if (c !== 'autres') v[c] = niv[c];
    for (c in plan) v[c] = plan[c];
    if (miroir) {
      g = reflet(g); v.sol = echange(v.sol); v.fn = echange(v.fn); v.bogue = echange(v.bogue); v.bogueFn = echange(v.bogueFn);
      v.cmd = 'AGDPRTSF'.split('').filter(function (t) { return echange(niv.cmd).indexOf(t) >= 0; }).join('');
      ['dit', 'mot', 'piste', 'aide', 'retenir'].forEach(function (n) { v[n] = echangeMots(v[n]); });
    }
    for (q = 0; q < k; q++) g = quart(g);
    v.g = g;
    return v;
  }
  // Toutes les vues jouables d'une mission (miroir : true ou false, choisi une fois par partie pour que « l'autre côté »
  // reste vrai d'une mission à l'autre). La première est toujours la mission telle qu'elle est écrite, ou son reflet.
  function variantes(niv, miroir) {
    var r = [];
    [niv].concat(niv.autres || []).forEach(function (plan, a) {
      for (var k = 0; k < 4; k++) { var v = vue(niv, plan, k, !!miroir); v.vue = a + '-' + k + (miroir ? 'm' : ''); if (!caches(v).length) r.push(v); }
    });
    return r.length ? r : [vue(niv, niv, 0, false)];
  }

  var Robot = { NIVEAUX: NIVEAUX, GRANDES: GRANDES, AGES: AGES, typo: typo, caches: caches, variantes: variantes, DIRS: DIRS, lire: lire, analyser: analyser, ecrire: ecrire, compter: compter,
    executer: executer, plusCourt: plusCourt, libre: libre, id: id, FORMES: FORMES, recouvre: recouvre, cachePar: cachePar };
  if (typeof module !== 'undefined' && module.exports) module.exports = Robot;
  else racine.Robot = Robot;
})(typeof window !== 'undefined' ? window : this);
