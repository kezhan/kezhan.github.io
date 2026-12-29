/* Les raisons des fils que le réseau fabrique tout seul (reseau.js, etoiles.js) : une idée et celle qui la prépare, une idée et un jeu, une personne, un essai.
 * RAISONS[a][b] : pourquoi a et b se tiennent. L'ordre compte : la phrase parle de a, puis de b, et les deux dessins se lisent dans ce sens (reseau.js, ordre). Pour deux idées, a est toujours celle qui vient avant.
 * Une raison ne crée pas de fil et ne change ni les voisines ni les cartes à gagner : elle remplace seulement la phrase toute faite. Un nouveau fil, lui, s'écrit dans fils.js.
 * Une phrase, parfois deux, 150 signes au plus, dite par la voix : ni sigle, ni formule. Une image se dit comme une image. Les sources : outils-jeux/sources.md. node univers/verifier-reseau.js contrôle tout. */
(function (racine) {
  'use strict';
  var RAISONS = {};
  function de(a, l) { var o = RAISONS[a] = RAISONS[a] || {}; for (var b in l) o[b] = l[b]; }
  /* ---------- une idée et celle qui la prépare : [celle d’avant, la suivante] ---------- */
  de('s:reunir', {
    's:echange': 'Réunis huit billes et cinq billes : il y en a plus de dix. On met alors un paquet de dix de côté, et c’est plus facile à compter.',
    's:ordre': 'Trois coccinelles rejoignent les deux autres, ou le contraire : une fois réunies, il y en a toujours cinq.',
    's:paquets': 'Réunir quatre, et quatre, et encore quatre, c’est long : quand les paquets sont pareils, on dit trois fois quatre.'
  });
  de('s:echange', {
    's:decimaux': 'Dix unités s’échangent contre une dizaine ; au magasin, dix pièces de dix centimes s’échangent contre un euro.',
    's:fractions': 'Dix cubes valent une barre ; une moitié de gâteau vaut deux quarts. On échange, et la quantité ne change pas.',
    's:distribuer': 'Douze, c’est un paquet de dix et deux. Pour sept fois douze, on compte donc sept fois dix, puis sept fois deux.'
  });
  de('s:ordre', {
    's:relatifs': 'Avancer de cinq puis reculer de deux, ou l’inverse : comme pour une addition, l’ordre ne change pas l’arrivée.',
    's:lettres': 'Dans un panier, on peut regrouper les pommes, puis les poires, sans changer le total. Avec les a et les b, c’est pareil.',
    's:groupe': 'Pour additionner, l’ordre ne compte pas. Dans certains groupes, si : mets tes chaussures avant tes chaussettes, et tu verras !'
  });
  de('s:relatifs', {
    's:lettres': 'Avancer, reculer : une lettre peut cacher l’un ou l’autre, car le nombre qu’elle remplace peut être sous zéro.',
    's:vecteurs': 'Avancer ou reculer sur un trottoir, c’est déjà suivre une flèche. Dans une cour, la flèche peut partir dans tous les sens.',
    's:groupe': 'Reculer défait ce qu’avancer a fait. Dans un groupe aussi, chaque geste a son contraire, comme ouvrir et fermer un robinet.',
    's:signes': 'Reculer, c’est regarder de l’autre côté de zéro. Fais demi-tour deux fois : tu regardes de nouveau devant toi.',
    's:fleches': 'Avancer de cinq, reculer de cinq : on n’a pas bougé. Au tir à la corde, deux forces opposées et égales s’annulent aussi.',
    's:superposer': 'Avancer de trois, reculer de trois : on est revenu à zéro. Une bosse et un creux pareils s’annulent aussi, et c’est le silence.',
    's:lentille': 'On compte d’un côté de zéro, puis de l’autre. Pour une lentille, on compte ainsi les distances de part et d’autre du verre.',
    's:perdue': 'Reculer de cinq ici, avancer de cinq là : le total n’a pas bougé. L’énergie que l’un perd, un autre la gagne.'
  });
  de('s:lettres', {
    's:fonctions': 'Une lettre peut remplacer n’importe quel nombre. Change ce nombre petit à petit, et une courbe se dessine.',
    's:anneau': 'Les calculs avec des lettres s’ajoutent et se multiplient, comme les nombres : c’est un bel exemple d’anneau.',
    's:equation': 'Une lettre tient la place d’un nombre. Celui qu’on ne connaît pas encore reçoit donc un nom, et l’on part à sa recherche.',
    's:carrecoupe': 'Avec des lettres, un seul dessin du carré coupé vaut pour toutes les tailles, du timbre-poste au terrain de jeu.'
  });
  de('s:decimaux', {
    's:fonctions': 'Entre un et deux, il y a un virgule un, un virgule deux… Ces nombres serrés servent à placer les points d’une courbe.',
    's:aire': 'Les dixièmes coupent un côté du carré en dix. Coupe aussi l’autre côté, et tu as cent petites cases pour mesurer.',
    's:froid': 'Avec ses dixièmes, un thermomètre voit ce que ta main ne sent pas : deux seaux qui se touchent finissent pareils.'
  });
  de('s:vecteurs', {
    's:matrices': 'Pour ajouter deux déplacements, on ajoute les pas de côté, puis les pas en avant. Un tableau fait pareil, case par case.',
    's:espace': 'Les flèches s’ajoutent et s’étirent. Un son aussi : on le mélange à un autre, on le rend plus fort. Les mêmes règles servent.',
    's:etirer': 'Deux fois la même flèche, bout à bout, font une flèche deux fois plus longue : c’est comme refaire le même pas.',
    's:scalaire': 'Pousse un chariot de biais : seule la part de ta flèche qui va dans le sens du chemin le fait avancer.',
    's:newton': 'Ton pied pousse le ballon devant, le vent le pousse de côté : il part entre les deux, car les forces s’ajoutent comme des flèches.',
    's:champelec': 'Une carte du vent met une petite flèche en chaque lieu. Le champ électrique est aussi une carte pleine de flèches.'
  });
  de('s:groupe', {
    's:anneau': 'Un groupe a une seule opération, comme l’addition. Un anneau en a deux : l’addition et la multiplication y vivent ensemble.',
    's:espace': 'Un groupe dit comment ajouter. L’espace vectoriel a un geste de plus : agrandir, comme avec deux doigts sur un écran.'
  });
  de('s:distribuer', {
    's:anneau': 'Sept fois douze, c’est sept fois dix plus sept fois deux : cette coupure relie les deux opérations d’un anneau.',
    's:signes': 'Quand on coupe un calcul en deux morceaux, le total doit rester juste. C’est cela qui oblige moins par moins à faire plus.',
    's:carrecoupe': 'Pour calculer vite, on coupe un rectangle en deux. Coupe un carré dans les deux sens, et quatre morceaux apparaissent.'
  });
  de('s:fonctions', {
    's:espace': 'Deux courbes s’ajoutent hauteur par hauteur, comme deux sons qui se mélangent : elles aussi ont leur espace.',
    's:action': 'Chaque trajet possible de la balle est une courbe. On calcule un nombre pour chacune, et l’on compare ces nombres.',
    's:octaves': 'Une courbe le montre : au piano, les touches avancent à pas égaux, mais la fréquence grimpe de plus en plus vite.',
    's:demitons': 'Dessine la fréquence de chaque touche du piano : la courbe monte de plus en plus vite, mais l’oreille entend des pas égaux.',
    's:superposer': 'Pour ajouter deux courbes, on ajoute leurs hauteurs. Un casque antibruit ajoute au bruit la courbe contraire.',
    's:joule': 'Une courbe le montre : deux fois plus de courant dans un fil, quatre fois plus de chaleur perdue. Elle grimpe vite !',
    's:induction': 'Regarde la pente de la courbe, pas sa hauteur : l’aimant s’arrête, la courbe devient plate, et le courant s’éteint.',
    's:refraction': 'Une courbe aide à prévoir : plus le rayon arrive penché sur l’eau, plus il se plie, mais pas à pas égaux.',
    's:photon': 'Une courbe a trahi les grains : avec du rouge, aucun électron ne sort, puis à partir d’une certaine couleur, ils sortent.',
    's:agitation': 'Une courbe peut raconter une foule : ici, combien de molécules de l’air vont lentement, et combien vont très vite.',
    's:capacite': 'Dessine la température du sable et celle de la mer, heure par heure : la courbe du sable grimpe bien plus vite.',
    's:diffusion': 'Dessine la température le long d’une cuillère posée dans la soupe : c’est une courbe, et elle s’aplatit peu à peu.',
    's:travail': 'Donne la hauteur du wagon, et la courbe te rend sa vitesse : l’une se calcule à partir de l’autre.',
    's:polariseurs': 'Une courbe peut descendre, puis remonter. Tourne un filtre devant un autre : la lumière baisse, s’éteint, puis revient.'
  });
  de('s:matrices', {
    's:espace': 'Une photo en gris est un tableau de nombres. On peut l’éclaircir, ou en mélanger deux : les tableaux ont aussi leur espace.',
    's:composer': 'Un tableau de nombres peut commander un geste, comme tourner une photo. Deux tableaux font deux gestes à la suite.',
    's:solide': 'Un tableau range plusieurs nombres. Il en faut un pour dire comment une raquette lancée en l’air tourne dans chaque sens.',
    's:simultane': 'Un tableau de nombres traduit les heures et les lieux du quai dans ceux du train, un peu comme un dictionnaire.'
  });
  de('s:etirer', {
    's:espace': 'Étirer une flèche et l’ajouter à une autre : avec deux flèches bien choisies, ces gestes mènent partout sur une feuille.',
    's:scalaire': 'Étire une flèche deux fois : son ombre sur l’autre double aussi, et le nombre obtenu est deux fois plus grand.',
    's:complexes': 'Un nombre ordinaire allonge une flèche ou la retourne. Un nombre complexe peut aussi la faire tourner, comme une aiguille.',
    's:tenseur': 'Un nombre multiplie une flèche et l’étire en entier. Ici, on multiplie deux flèches, et chaque produit garde sa case.'
  });
  de('s:partager', {
    's:paquets': 'Partage douze fraises dans trois assiettes : quatre dans chacune. À l’envers, trois assiettes de quatre refont douze.',
    's:equation': 'Douze fraises pour trois assiettes : quatre chacune. Trois boîtes pareilles qui pèsent douze en tout : quatre chacune aussi.'
  });
  de('s:paquets', {
    's:paniers': 'Dans « trois fois quatre », un nombre compte les paquets, l’autre ce qu’il y a dedans. Porte des paniers, et tu sens la différence.',
    's:proportion': 'Un paquet contient quatre yaourts, trois paquets en contiennent douze : trois fois plus de paquets, trois fois plus de yaourts.',
    's:ressort': 'Deux paquets de deux font quatre. Appuie deux fois plus sur la grenouille : elle saute à peu près quatre fois plus haut.'
  });
  de('s:paniers', {
    's:tourner': 'Trois paniers de six, six paniers de trois : le total est le même. Range les pommes en rectangle, tourne-le, et tu le vois.',
    's:etirer': 'Dans « trois paniers de six pommes », le trois agrandit, et les pommes restent des pommes. Trois fois une flèche reste une flèche.'
  });
  de('s:tourner', {
    's:distribuer': 'Des salades bien rangées font un rectangle. On peut le tourner, et aussi le couper en deux pour compter plus vite.',
    's:aire': 'Compter les salades d’un potager ou les carreaux d’un mur, c’est le même geste : une longueur fois une largeur.',
    's:composer': 'Trois fois six ou six fois trois, c’est pareil. Mais tourner une photo puis l’étirer en largeur, ou l’inverse, non !'
  });
  de('s:signes', {
    's:etirer': 'Moins un fait faire demi-tour à un nombre, de l’autre côté de zéro. Il fait aussi faire demi-tour à une flèche.',
    's:complexes': 'Multiplier par moins un, c’est faire un demi-tour. Et un quart de tour ? Les nombres complexes savent le faire.'
  });
  de('s:complexes', {
    's:composer': 'Avec les nombres complexes, tourner puis agrandir, ou l’inverse, c’est pareil. Avec les tableaux, l’ordre se met à compter.'
  });
  de('s:composer', {
    's:tenseur': 'Tourner puis étirer n’est pas étirer puis tourner. Dans le produit qui garde tout aussi, échanger les deux change le résultat.'
  });
  de('s:espace', {
    's:tenseur': 'Chaque flèche vit dans son espace. Leur produit vit dans un espace plus grand, avec une place pour chaque paire.',
    's:generale': 'Sur une feuille plate, les flèches s’ajoutent partout. Sur un monde courbe, cela ne marche bien que tout près de soi.',
    's:fourier': 'Sur une feuille, deux flèches de base suffisent pour aller partout. Pour les sons, les flèches de base sont des vagues rondes.',
    's:maxwell': 'Les champs s’ajoutent, comme des flèches. C’est pourquoi les rayons de deux lampes se croisent sans se cogner.'
  });
  de('s:pousser', {
    's:frotter': 'Pousse une caisse sur du carrelage, puis sur un tapis : la même poussée la mène moins loin, car le tapis freine.',
    's:aimants': 'Pour pousser une porte, on la touche. Deux aimants se poussent ou se tirent sans se toucher : c’est aussi une force.',
    's:levier': 'Pousse une porte tout près de ses gonds, puis près de la poignée : l’endroit où l’on pousse change tout, comme sur un levier.'
  });
  de('s:frotter', {
    's:vitesse': 'Sur un sol lisse, la bille garde longtemps sa vitesse. Sur un tapis, elle la perd vite, et arrive bien plus tard.',
    's:fleches': 'Tu pousses une caisse, le sol la retient : dessine deux flèches opposées. Si elles sont égales, la caisse reste sur place.'
  });
  de('s:levier', {
    's:fleches': 'Avec un levier, il faut dire où l’on pousse, dans quel sens et avec quelle force : une flèche montre les trois à la fois.',
    's:solide': 'Un levier tourne autour d’un appui, une roue autour de son axe : dans les deux, la distance au centre compte beaucoup.'
  });
  de('s:aimants', {
    's:poids': 'Un aimant attire le fer sans le toucher. La Terre aussi t’attire sans te toucher : c’est ton poids, mais ce n’est pas un aimant qui le fait.',
    's:champelec': 'Autour d’un aimant, la limaille de fer dessine des lignes. Autour d’une charge aussi, on peut dessiner ce qui pousse ou tire.'
  });
  de('s:fleches', {
    's:poids': 'Une force se dessine par une flèche. Celle de ton poids pointe vers le sol ; sur la Lune, elle serait six fois plus courte.',
    's:newton': 'Quand les flèches des forces se compensent, la vitesse ne change pas. Quand l’une l’emporte, la vitesse change.'
  });
  de('s:vitesse', {
    's:newton': 'À vélo, tu as une vitesse. Pédaler plus fort ou freiner la change : une force sert à cela, changer la vitesse.',
    's:restreinte': 'Marche sur un tapis roulant : tu vas plus vite. La lumière, elle, garde la même vitesse pour tout le monde.',
    's:voyage': 'Le son a une vitesse, comme un coureur : il lui faut environ trois secondes pour un kilomètre. Le tonnerre arrive donc en retard.',
    's:retard': 'Un coureur met du temps à traverser le stade. La lumière aussi met du temps : huit minutes, depuis le Soleil.',
    's:agitation': 'On voit la vitesse d’un coureur. Celle des molécules de l’air ne se voit pas, elle se sent : plus elles filent, plus il fait chaud.',
    's:horloge': 'À la même vitesse, un chemin plus long prend plus de temps. Vue du sol, l’horloge de la fusée bat donc moins souvent.',
    's:debit': 'La vitesse compte les mètres en une seconde, le débit compte les litres en une minute. Ton robinet aussi a un débit.'
  });
  de('s:poids', {
    's:gravitation': 'Ton poids, c’est la Terre qui t’attire. Elle attire aussi la Lune, de la même façon, même de très loin.',
    's:travail': 'C’est ton poids qui te fait descendre la piste. Pourtant, si rien ne freine, un wagon plein n’arrive pas plus vite qu’un vide.'
  });
  de('s:newton', {
    's:gravitation': 'Sans aucune force, la Lune filerait tout droit. La Terre l’attire, et sa route se courbe sans arrêt : voilà pourquoi elle tourne.',
    's:solide': 'Une force change la vitesse d’un chariot. Elle peut aussi faire tourner une roue, plus ou moins vite selon l’endroit où est son poids.',
    's:action': 'Newton suit la balle instant après instant, force par force. La moindre action regarde tout le trajet d’un coup, et trouve le même.',
    's:restreinte': 'Les règles de Newton suffisent pour un vélo ou une fusée. Tout près de la vitesse de la lumière, il faut celles d’Einstein.'
  });
  de('s:gravitation', {
    's:generale': 'Pour Newton, la Terre attire la Lune. Einstein le raconte autrement : la Lune va au plus droit dans un espace-temps courbé.',
    's:champelec': 'La Terre attire de loin, une charge aussi, et la distance les affaiblit pareil. Mais une charge peut aussi repousser.'
  });
  de('s:restreinte', {
    's:generale': 'La première relativité parle de voyageurs qui filent tout droit. La seconde ajoute la gravité, et l’espace-temps se courbe.',
    's:masse': 'La lumière va à la même vitesse pour tous. En suivant cette idée jusqu’au bout, Einstein a trouvé que la masse est de l’énergie.',
    's:simultane': 'La lumière va à la même vitesse pour le quai et pour le train. C’est pour cela que leurs « en même temps » sont différents.'
  });
  de('s:accord', {
    's:rapports': 'Deux notes qui vont bien ensemble forment une fraction simple. Pour passer à une troisième note, on enchaîne deux fractions.',
    's:demitons': 'Du do au do suivant, il y a deux fois plus de vagues. Entre les deux, le piano range douze pas, pareils pour l’oreille.'
  });
  de('s:fractions', {
    's:rapports': 'Prendre la moitié d’un tiers de gâteau, c’est multiplier deux fractions. Enchaîner deux pas de musique, c’est le même calcul.',
    's:accord': 'Pince la moitié d’une corde de guitare, ou ses deux tiers : ces fractions donnent des notes qui vont bien avec la corde entière.',
    's:pois': 'Un quart de tarte, c’est une part sur quatre. Chez les petits-enfants des pois, environ un sur quatre est ridé.'
  });
  de('s:proportion', {
    's:rapports': 'Trois fois plus de pains, trois fois plus cher. Une octave plus haut, deux fois plus de vagues : là aussi, on multiplie.',
    's:hertz': 'En dix fois plus de temps, il passe dix fois plus de vagues. On compte donc dix secondes, on divise par dix, et l’on a les hertz.',
    's:ohm': 'Trois fois plus de pains coûtent trois fois plus. Trois fois plus de poussée font passer trois fois plus de courant.',
    's:couleurs': 'En cuisine, les proportions font le goût. Avec des lampes, elles font la couleur : plus de rouge que de vert, et voilà de l’orange.',
    's:retard': 'Deux fois plus loin, deux fois plus de temps de voyage : la lumière d’une étoile lointaine est donc partie il y a très longtemps.',
    's:lentille': 'Sur une photo, tout est plus petit, mais bien proportionné. L’image d’une lentille garde ainsi la forme de l’objet.',
    's:froid': 'Mélange un litre d’eau chaude et deux litres d’eau froide : le froid compte double, et le mélange est plutôt frais.',
    's:chaine': 'Deux fois plus d’eau qui tombe, deux fois plus de lampes allumées : c’est comme cela qu’on prévoit ce que donne un barrage.',
    's:puissance': 'Laisse une lampe allumée trois fois plus longtemps, elle prend trois fois plus d’énergie : le compteur suit la proportion.',
    's:grain': 'Deux fois plus de grains, et chaque bande en reçoit à peu près deux fois plus : un seul surprend, la foule se prévoit.',
    's:pyramide': 'À chaque étage, il reste environ dix fois moins d’énergie. Mille, cent, dix, un : en haut, il n’y a plus grand-chose à manger.'
  });
  de('s:rapports', {
    's:octaves': 'D’une note à l’autre, on multiplie. Avec des octaves, on multiplie par deux à chaque pas : deux, quatre, huit, seize…',
    's:comma': 'Monter d’une quinte, c’est toujours la même multiplication. Après douze quintes, on retombe presque sur le même nom de note.'
  });
  de('s:octaves', {
    's:comma': 'Douze quintes devraient arriver au même endroit que sept octaves. Il manque un cheveu : l’oreille fine l’entend.',
    's:douzieme': 'Une octave double la fréquence. Pour y aller en douze pas égaux, on fait douze fois la même petite multiplication.'
  });
  de('s:comma', {
    's:douzieme': 'Au bout du cercle des quintes reste un petit écart. En douze pas égaux, on le partage, et le piano sonne bien partout.'
  });
  de('s:trembler', {
    's:aigu': 'Tout son est un tremblement. Quand il est rapide, comme les ailes du moustique, il est aigu ; quand il est lent, il est grave.'
  });
  de('s:aigu', {
    's:fort': 'Un tremblement rapide fait un son aigu, un grand tremblement fait un son fort. Le moustique est aigu, mais pas fort !'
  });
  de('s:fort', {
    's:hertz': 'La hauteur de la vague dit si le son est fort. Pour savoir s’il est aigu, on compte les vagues en une seconde : ce sont les hertz.'
  });
  de('s:hertz', {
    's:accord': 'Une note fait deux cents vagues par seconde, l’autre trois cents : trois contre deux, et l’oreille entend une quinte.',
    's:voyage': 'Les hertz comptent les vagues qui passent en une seconde. Reste à savoir à quelle allure elles viennent de la guitare jusqu’à toi.'
  });
  de('s:voyage', {
    's:superposer': 'Deux sons voyagent dans la même pièce et se croisent. Là où une bosse rencontre un creux, on n’entend presque plus rien.',
    's:maxwell': 'Le son a besoin d’air pour voyager. La lumière est une onde, elle aussi, mais elle traverse même l’espace vide.'
  });
  de('s:superposer', {
    's:fourier': 'Deux vagues ensemble en font une troisième. Avec beaucoup de vagues rondes, on peut même fabriquer une vague carrée.',
    's:franges': 'Deux sons peuvent faire du silence, si leurs vagues se contrarient. Deux lumières peuvent faire du noir, pour la même raison.',
    's:niveaux': 'Sur une corde de guitare, les vagues vont, reviennent et s’ajoutent : seules certaines tiennent. Dans l’atome aussi.'
  });
  de('s:scalaire', {
    's:fourier': 'L’ombre d’une flèche sur une autre dit ce qu’elles ont en commun. On cherche ainsi la part de chaque vague dans un son.',
    's:polariseurs': 'Deux flèches en croix ne se font aucune ombre. Deux filtres en croix non plus ne laissent rien passer.'
  });
  de('s:fourier', {
    's:echantillon': 'Un son est fait de plusieurs vagues. L’ordinateur doit prendre assez de points pour suivre la plus serrée ; les autres suivent.',
    's:diffusion': 'Toute vague est une somme : Joseph Fourier y a pensé en étudiant la chaleur, pour savoir comment une barre chaude refroidit.',
    's:incertitude': 'Une note très brève n’a pas de hauteur nette : il faut plusieurs vagues pour la reconnaître. L’électron suit la même règle.'
  });
  de('s:lampe', {
    's:conduire': 'La lampe brille quand la boucle est fermée. Une clé en métal peut boucher le trou, une gomme non.',
    's:courant': 'Le courant fait le tour, comme un train sur ses rails. Le train ne laisse pas de wagon à la lampe : tout revient à la pile.'
  });
  de('s:conduire', {
    's:courant': 'Le métal laisse passer le courant sans en garder : au bout du fil, il en sort autant qu’il en est entré.'
  });
  de('s:courant', {
    's:eclat': 'Le même courant traverse toute la boucle. Ajoute une pile, et il en passe plus, partout à la fois : la lampe brille davantage.',
    's:chaine': 'Le courant fait le tour sans s’user. Ce qui voyage du barrage jusqu’à ta lampe, et qu’elle utilise, c’est l’énergie.'
  });
  de('s:eclat', {
    's:serie': 'Sur une seule boucle, deux lampes se partagent la poussée. À la maison, chacune a la sienne : la cuisine n’affaiblit pas le salon.',
    's:ohm': 'Plus de piles, plus de lumière. La loi d’Ohm dit combien : deux fois plus de poussée, deux fois plus de courant.'
  });
  de('s:ohm', {
    's:joule': 'La loi d’Ohm relie la poussée et le courant. Dans les longues lignes, on pousse très fort pour faire passer peu de courant.',
    's:induction': 'Dans la loi d’Ohm, il faut une poussée. Une pile la donne, et un aimant qui bouge aussi : c’est la dynamo d’un vélo.'
  });
  de('s:champelec', {
    's:induction': 'Un champ agit de loin sur les charges. Approche un aimant d’une bobine de fil : tant qu’il bouge, elles se mettent en route.',
    's:photon': 'Dans le métal, chaque électron est retenu par des charges contraires. Il faut un grain de lumière assez fort pour l’en arracher.'
  });
  de('s:induction', {
    's:maxwell': 'Un aimant qui bouge crée un champ électrique. L’inverse marche aussi, et les deux ensemble s’en vont : c’est la lumière.'
  });
  de('s:ombre', {
    's:noir': 'Dans une ombre, il arrive moins de lumière. Dans le noir complet, il n’en arrive plus du tout, et l’on ne voit rien.'
  });
  de('s:noir', {
    's:miroir': 'On voit un objet quand sa lumière entre dans l’œil. Devant un miroir, la tienne rebondit et revient : tu te vois toi-même.',
    's:couleurs': 'Sans lumière, il n’y a plus de couleurs. Allume une lampe rouge, une verte, une bleue : presque toutes reviennent.'
  });
  de('s:miroir', {
    's:retard': 'La lumière va jusqu’au miroir et revient. Cela prend un peu de temps, mais si peu que tu ne t’en rends pas compte.',
    's:refraction': 'À la surface d’un lac, une partie de la lumière rebondit comme sur un miroir. L’autre entre dans l’eau, et change de direction.',
    's:horloge': 'Un rayon rebondit sur un miroir. Mets deux miroirs face à face : il va et vient, régulier comme une horloge.'
  });
  de('s:retard', {
    's:refraction': 'La lumière met du temps à voyager, et plus encore dans l’eau que dans l’air. C’est en ralentissant qu’elle se plie.',
    's:horloge': 'La lumière met du temps pour aller d’un miroir à l’autre : chaque aller-retour peut donc servir de tic-tac.'
  });
  de('s:refraction', {
    's:lentille': 'La lumière se plie en entrant dans le verre. Si le verre est bombé, les rayons se rejoignent : c’est le secret de la loupe.',
    's:franges': 'En entrant dans l’eau, la lumière ralentit et ses vagues se serrent. Les bandes claires et noires se rapprochent aussi.'
  });
  de('s:maxwell', {
    's:franges': 'Maxwell a montré par le calcul que la lumière est une onde. Les bandes de Thomas Young l’avaient déjà fait deviner.'
  });
  de('s:franges', {
    's:photon': 'Les bandes noires montrent que la lumière fait des vagues. Pourtant, elle arrive par grains : il faut les deux idées pour la comprendre.'
  });
  de('s:tiede', {
    's:fondre': 'Un glaçon dans un verre d’eau tiède lui prend de la chaleur : il fond, et ta boisson refroidit.',
    's:pull': 'Le chaud et le froid mélangés deviennent tièdes. Un pull ralentit cela : ta chaleur file moins vite dans l’air de l’hiver.'
  });
  de('s:fondre', {
    's:pull': 'Pour fondre, la glace a besoin de chaleur. Emballe-la dans un pull : la chaleur entre moins vite, et elle fond plus tard.',
    's:agitation': 'Dans la glace, les molécules tremblent sur place. Chauffe : elles se mettent à glisser, puis elles s’envolent en vapeur.'
  });
  de('s:pull', {
    's:froid': 'Le pull n’arrête pas un froid qui voudrait entrer : il garde ta chaleur. Avoir froid, c’est la sentir partir.'
  });
  de('s:froid', {
    's:agitation': 'La chaleur va du chaud vers le froid. De tout près, des grains très agités bousculent des grains plus calmes.',
    's:capacite': 'Donne la même chaleur à un seau d’eau et à un seau de sable : le sable devient bien plus chaud que l’eau.',
    's:perdue': 'La chaleur passe d’un objet à l’autre sans disparaître. L’énergie d’une balle qui s’arrête est devenue un peu de chaleur.'
  });
  de('s:capacite', {
    's:diffusion': 'Plus une matière avale de chaleur, plus la chaleur met de temps à la traverser, si tout le reste est pareil.',
    's:carnot': 'L’eau emporte beaucoup de chaleur sans trop se réchauffer : c’est pour cela qu’elle refroidit bien des moteurs.'
  });
  de('s:agitation', {
    's:entropie': 'Les molécules s’agitent au hasard. Le lait se mélange donc au café, et n’en ressort jamais tout seul.'
  });
  de('s:diffusion', {
    's:entropie': 'La chaleur s’étale, elle ne se rassemble jamais toute seule dans un coin. Des billes secouées dans une boîte font pareil.'
  });
  de('s:elan', {
    's:ressort': 'La bille met son élan en réserve en montant, la grenouille en appuyant sur son ressort. Lâche tout : la réserve sert !'
  });
  de('s:ressort', {
    's:chaine': 'Le ressort garde ton effort, puis le rend. L’eau en haut de la montagne garde aussi de l’énergie, et la rend en tombant.'
  });
  de('s:chaine', {
    's:perdue': 'De la montagne à la lampe, l’énergie change de costume. À chaque étape, un peu devient chaleur : éparpillée, mais pas perdue.',
    's:puissance': 'L’énergie arrive du barrage jusqu’à ta maison. Le compteur dit combien tu en prends ; la puissance, à quelle allure.'
  });
  de('s:perdue', {
    's:puissance': 'L’énergie ne disparaît pas, elle change. Une bouilloire en change beaucoup en trois minutes : elle est puissante.',
    's:travail': 'L’énergie ne se perd pas : sur les montagnes russes, la hauteur devient vitesse, puis la vitesse redevient hauteur.'
  });
  de('s:carrecoupe', {
    's:travail': 'Un carré deux fois plus large est quatre fois plus grand. Pour aller deux fois plus vite en bas, il faut partir quatre fois plus haut.',
    's:horloge': 'Un carré coupé en morceaux prouve une règle sur les triangles. Elle donne la longueur du zigzag de la lumière.'
  });
  de('s:travail', {
    's:carnot': 'En descendant, toute la hauteur peut devenir vitesse. Avec la chaleur, c’est impossible : un moteur doit en laisser une part.',
    's:masse': 'Serrer un ressort, c’est lui donner de l’énergie. Il devient un tout petit peu plus lourd, trop peu pour une balance.'
  });
  de('s:entropie', {
    's:carnot': 'Rien ne se démélange tout seul. À cause de cette règle, même le meilleur des moteurs doit rejeter de la chaleur.'
  });
  de('s:deuxportes', {
    's:grain': 'La bille passe par une porte, la vague par les deux. La lumière arrive grain par grain, et dessine pourtant des bandes de vague.'
  });
  de('s:grain', {
    's:polariseurs': 'Un grain de lumière passe le filtre, ou ne passe pas : jamais une moitié. S’il passe, il ressort changé.',
    's:incertitude': 'On ne peut pas dire où tombera le prochain grain. L’électron a aussi son flou, et un meilleur appareil n’y change rien.'
  });
  de('s:horloge', {
    's:simultane': 'Si une horloge qui file bat autrement, « maintenant » n’est plus le même pour tous : le quai et le train ont deux avis.'
  });
  de('s:polariseurs', {
    's:incertitude': 'Un filtre change la lumière qui le traverse. Pour l’électron aussi, préciser une chose en rend une autre plus floue.'
  });
  de('s:incertitude', {
    's:niveaux': 'Plus on serre l’électron, plus il est vif. Enfermé dans l’atome, il ne s’arrête jamais : sa première marche n’est pas à zéro.'
  });
  de('s:photon', {
    's:niveaux': 'Un grain de lumière naît quand l’électron descend d’une marche. Chaque saut a sa couleur : c’est le rouge des tubes au néon.'
  });
  de('s:oignon', {
    's:troiscellules': 'La peau d’oignon est faite de cellules. Une feuille et ta joue aussi. La bactérie, elle, n’en a qu’une seule.'
  });
  de('s:troiscellules', {
    's:milliards': 'Tout ce qui vit est fait de cellules, et chaque cellule vient d’une autre qui s’est partagée. Les tiennes aussi !',
    's:passer': 'Toutes tes cellules ont faim, même celles de tes orteils. Le sang leur porte les petits grains de sucre du repas.',
    's:gardes': 'Une bactérie est une seule cellule. Les gardes du sang aussi sont des cellules : l’une peut avaler l’autre !',
    's:feuille': 'Les cellules d’une feuille ont des grains verts, celles du chat non. C’est dans ces grains que la plante fabrique son sucre.',
    's:adn': 'Feuille, animal ou bactérie : chaque sorte de cellule a son plan, écrit avec les quatre mêmes lettres.'
  });
  de('s:milliards', {
    's:ensemble': 'Une cellule en fait deux, puis quatre, puis huit. Une maladie peut se répandre de la même façon : protéger beaucoup de monde casse la chaîne.',
    's:geante': 'Pour grandir, ton corps fabrique surtout plus de cellules, pas des cellules énormes : une géante aurait faim en son milieu.',
    's:adn': 'Quand une cellule se partage, chaque moitié reçoit le plan entier. Il s’ouvre comme une fermeture éclair, puis se recopie.'
  });
  de('s:trajet', {
    's:passer': 'La pomme descend dans ton ventre. Pour nourrir tes jambes, il faut encore la couper assez petit pour passer dans le sang.'
  });
  de('s:passer', {
    's:replis': 'Les aliments passent dans le sang à travers la paroi de l’intestin. Plus elle a de replis, plus il y a de place pour passer.',
    's:carburant': 'Le sucre du pain passe dans ton sang. Dans tes cellules, il rencontre l’oxygène : voilà ton goûter devenu énergie.'
  });
  de('s:aire', {
    's:replis': 'Mesure l’aire d’une serviette, puis froisse-la dans ta main : elle tient peu de place, et sa surface est la même. L’intestin fait pareil.',
    's:carrecoupe': 'L’aire du grand carré, c’est celle de ses quatre morceaux réunis : comme dans un puzzle, rien ne manque et rien ne dépasse.'
  });
  de('s:souffle', {
    's:airmuscle': 'Un muscle sous tes poumons fait entrer l’air. Ensuite, le sang emporte l’oxygène jusqu’à tes jambes qui courent.'
  });
  de('s:airmuscle', {
    's:carburant': 'L’oxygène arrive au muscle avec le sang. Là, il sert à tirer l’énergie du sucre, et courir te donne chaud.',
    's:pompes': 'Le sang porte l’oxygène aux muscles, puis va en rechercher aux poumons. Pour ces deux voyages, il faut deux pompes.'
  });
  de('s:carburant', {
    's:montagne': 'Tes cellules ont besoin d’oxygène pour travailler. En haute montagne, chaque bouffée en contient moins : on s’essouffle vite.',
    's:bilanplante': 'Tes cellules utilisent du sucre et de l’oxygène, jour et nuit. Celles de la plante aussi : elle respire.'
  });
  de('s:pouls', {
    's:pompes': 'À chaque battement, deux pompes poussent ensemble : l’une vers tes poumons, l’autre vers tout ton corps.'
  });
  de('s:pompes', {
    's:debit': 'Compte les coups de la pompe en une minute, multiplie par le sang envoyé à chaque coup : c’est le débit du cœur.'
  });
  de('s:mains', {
    's:gardes': 'Le savon chasse les microbes de tes mains. Si l’un d’eux entre par une écorchure, les gardes du sang prennent le relais.'
  });
  de('s:gardes', {
    's:vaccin': 'Les gardes arrivent vite, mais certains microbes demandent une défense sur mesure. Le vaccin la prépare d’avance.'
  });
  de('s:vaccin', {
    's:ensemble': 'Un vaccin protège celui qui le reçoit. Si presque toute la classe est protégée, la maladie ne trouve plus par où passer.'
  });
  de('s:graine', {
    's:saule': 'La graine démarre avec ses réserves. Ensuite, l’arbre ne se construit pas avec la terre du pot, mais surtout avec l’air et l’eau.',
    's:fleurfruit': 'La graine donne une plante, la plante une fleur, et la fleur un fruit avec des graines dedans : la boucle est bouclée.'
  });
  de('s:saule', {
    's:feuille': 'Le petit arbre a grossi sans manger la terre : ce sont ses feuilles qui fabriquent sa nourriture, avec l’air, l’eau et la lumière.'
  });
  de('s:feuille', {
    's:bilanplante': 'Le jour, la feuille fabrique du sucre avec la lumière. La nuit, l’usine s’arrête, et la plante vit sur ses réserves.'
  });
  de('s:poussin', {
    's:deuxvies': 'Le poussin qui sort de l’œuf ressemble déjà à un oiseau. La chenille aussi sort d’un œuf, mais elle devra tout changer.',
    's:utero': 'Le poussin mange le jaune de son œuf ; le bébé, lui, reçoit tout de sa maman par le cordon.'
  });
  de('s:quimange', {
    's:feuillemorte': 'Au menu du pré, il manque des convives : les vers et les champignons. Ils mangent les feuilles tombées et nourrissent le sol.',
    's:loutre': 'Au menu, tout se tient : la loutre mange l’oursin, l’oursin mange l’algue. Retire la loutre, et tout le repas change.',
    's:pyramide': 'La sauterelle mange l’herbe, et tout en haut, il y a la buse. À chaque repas, il passe peu d’énergie : les buses sont donc rares.'
  });
  de('s:pyramide', {
    's:lynxlievre': 'En haut de la pyramide, il y a peu de place : il faut beaucoup de lièvres pour un lynx. Quand ils manquent, les lynx aussi.'
  });
  de('s:loutre', {
    's:lynxlievre': 'La loutre mange des oursins, le lynx des lièvres : quand un chasseur devient rare, ceux qu’il mange peuvent devenir trop nombreux.'
  });
  de('s:ranger', {
    's:boites': 'Tes jouets font des tas différents si tu les ranges par couleur ou par taille. Les savants ont choisi : ce que l’animal a dans son corps.'
  });
  de('s:boites', {
    's:arbreparente': 'La boîte des poils est dans celle des quatre membres. Des boîtes emboîtées se dessinent aussi comme les branches d’un arbre.'
  });
  de('s:ressembler', {
    's:pois': 'Un chaton a un peu de chaque parent. Mendel a compté avec des pois, et trouvé une règle derrière ces ressemblances.',
    's:becs': 'Les petits ressemblent à leurs parents. Si seuls les gros becs trouvent à manger, les petits d’après auront des becs plus gros.'
  });
  de('s:pois', {
    's:adn': 'Mendel savait que quelque chose passe des parents aux enfants, mais pas quoi. Aujourd’hui on sait le lire : un plan en quatre lettres.'
  });
  de('s:adn', {
    's:proteine': 'Le plan n’a que quatre lettres. La cellule les lit trois par trois, comme des mots, et chaque mot désigne une pièce.',
    's:derivegenes': 'Un passage du plan peut exister en plusieurs versions. Par hasard, l’une d’elles peut n’être transmise à aucun petit : elle disparaît.'
  });
  de('s:becs', {
    's:generations': 'Une sécheresse a trié les becs en peu de temps. Recommence le tri vingt fois, et toute une foule de scarabées change de couleur.'
  });
  de('s:generations', {
    's:cousins': 'De génération en génération, un groupe change. Séparés très longtemps, deux groupes peuvent devenir deux espèces cousines.',
    's:derivegenes': 'En vingt générations, le tri change une foule. Dans un tout petit groupe, le hasard des naissances suffit à la changer aussi.'
  });
  de('s:arbreparente', {
    's:cousins': 'Dans l’arbre des cousins, nous avons notre branche, à côté de celle du chimpanzé. Aucun des deux ne descend de l’autre.'
  });
  de('s:equilibre', {
    's:equation': 'Enlève deux billes de chaque côté, et la balance reste droite. C’est ainsi qu’on dégage la boîte mystère, pas à pas.'
  });
  de('s:equation', {
    's:machine': 'Chercher l’inconnue, c’est regarder ce qui sort de la machine, et retrouver ce qui y était entré.',
    's:systeme': 'Une balance suffit pour trouver un poids inconnu. Pour en trouver deux, il faut une deuxième balance.'
  });
  de('s:machine', {
    's:systeme': 'Chaque machine à nombres dessine une ligne de points. Avec deux lignes, la réponse est à leur croisement.'
  });
  /* ---------- une personne et ce qu’elle a ouvert ; une carte et une idée ---------- */
  de('g:ahmes', {
    's:distribuer': 'Le scribe Ahmès multipliait en doublant : sept fois un nombre, c’était une fois, plus deux fois, plus quatre fois. Il coupait déjà pour calculer.',
    'j:jeu-3d-egypte': 'Le scribe Ahmès a laissé un rouleau de calculs, avec des pyramides dedans : on y cherche si leur pente est bien la bonne.'
  });
  de('g:archimede', {
    's:levier': 'Archimède a expliqué le levier : plus on appuie loin du pivot, plus on est fort. Essaie sur une balançoire à bascule.',
    'c:miroir-archimede': 'On raconte qu’Archimède a brûlé des bateaux avec des miroirs. C’est sans doute une légende : les plus vieux récits n’en parlent pas.',
    'c:levier': '« Donne-moi un point d’appui, et je soulèverai la Terre » : on prête cette phrase à Archimède, tant il aimait les leviers.',
    'j:jeu-experiences': 'On raconte qu’Archimède a trouvé une grande idée dans son bain. Une baignoire et des jouets suffisent pour une expérience.',
    'j:jeu-matiere': 'Archimède a expliqué ce qui flotte et ce qui coule. Au labo, devine d’abord, puis pose l’objet sur l’eau.',
    'j:jeu-engrenages': 'Archimède a étudié les leviers. Avec des roues dentées, c’est le même marché : moins de force, mais plus de chemin.'
  });
  de('g:brahmagupta', {
    's:relatifs': 'Brahmagupta parlait de biens et de dettes : avoir cinq pièces, ou en devoir cinq. Avancer et reculer, c’est la même idée.',
    's:signes': 'Brahmagupta l’a écrit il y a presque mille quatre cents ans : une dette multipliée par une dette donne un bien.',
    'c:zero': 'Brahmagupta l’avait déjà écrit : n’importe quel nombre multiplié par zéro donne zéro. C’est tout le pouvoir de cette carte.'
  });
  de('g:alkhwarizmi', {
    's:echange': 'Al-Khwârizmî a expliqué comment calculer avec dix chiffres : arrivé à dix, on ajoute un à la place d’à côté.',
    's:lettres': 'Al-Khwârizmî cherchait des nombres inconnus en écrivant tout avec des mots. Les lettres sont venues bien après lui.',
    'j:jeu-calcul': 'Al-Khwârizmî a écrit comment additionner et soustraire, place par place. Tu fais encore presque les mêmes gestes.',
    'j:jeu-algebre': 'Le mot algèbre vient d’un livre d’Al-Khwârizmî : « al-jabr », c’est remettre en place ce qui manque d’un côté.'
  });
  de('g:ibnnafis', {
    's:pompes': 'Ibn al-Nafis a compris que le sang quitte le cœur, traverse les poumons, puis revient au cœur : c’est le trajet d’une des deux pompes.',
    'j:jeu-3d-corps': 'Ibn al-Nafis a décrit le chemin du sang par les poumons. En voyage dans le corps, tu suis la même route.'
  });
  de('g:stevin', {
    's:decimaux': 'Simon Stevin a écrit un petit livre pour les marchands et ceux qui mesurent les champs : avec des dixièmes, tout devient plus simple.',
    'j:jeu-mesures': 'Simon Stevin rêvait de mesures coupées en dix. Ta règle lui donne raison : un centimètre y contient dix millimètres.'
  });
  de('g:galilee', {
    's:vitesse': 'Galilée a fait rouler des billes sur une pente en mesurant le temps : elles vont de plus en plus vite, et toujours selon la même règle.',
    'j:jeu-planetes': 'Galilée a tourné sa lunette vers Jupiter, et il a vu quatre petites lunes. De bonnes jumelles suffisent pour les revoir.'
  });
  de('g:kepler', {
    's:gravitation': 'Kepler a trouvé la forme du chemin des planètes, sans savoir ce qui les retient. La réponse est venue après lui : la gravitation.',
    'j:jeu-planetes': 'Kepler a vu que les planètes vont plus vite près du Soleil et plus lentement loin de lui.'
  });
  de('g:descartes', {
    's:fonctions': 'Descartes a relié les courbes et les calculs. Un point peut se dire avec deux nombres, comme une case à la bataille navale.',
    'j:jeu-tresor': 'Avec l’idée de Descartes, deux nombres suffisent pour dire où est un point. Une croix sur une carte au trésor se trouve ainsi.',
    'j:jeu-pixel': 'Troisième colonne, cinquième ligne : l’idée de Descartes, un point et deux nombres, sert à poser chaque carreau.'
  });
  de('g:leeuwenhoek', {
    's:troiscellules': 'Avec ses loupes, le marchand Leeuwenhoek a vu nager dans l’eau des êtres faits d’une seule cellule. Personne ne le croyait !',
    'c:loupe': 'Leeuwenhoek fabriquait des loupes petites comme une perle. Avec une seule, il a vu des bactéries.',
    'j:jeu-microscope': 'Leeuwenhoek regardait tout de très près : l’eau d’un lac, une puce, et même ce qu’il grattait sur ses dents.'
  });
  de('g:newton', {
    's:newton': 'Newton l’a écrit : sans force, on continue tout droit, à la même vitesse. Sur la glace d’une patinoire, on le sent presque.',
    's:gravitation': 'Newton a compris que la pomme et la Lune obéissent à la même loi : la Terre les attire toutes les deux.',
    'c:prisme': 'Newton a laissé entrer un rayon de soleil dans une chambre noire. Le prisme l’a étalé en couleurs, du rouge au violet.',
    'j:jeu-pomme': 'Newton a raconté qu’une pomme tombée au jardin l’avait fait réfléchir. Sur sa tête ? Ça, il ne l’a jamais dit !',
    'j:jeu-3d-fusee': 'Newton l’a dit : quand on pousse, on est poussé dans l’autre sens. La fusée pousse ses gaz vers le bas, et elle monte.'
  });
  de('g:lagrange', {
    's:action': 'Lagrange a trouvé une façon de calculer le mouvement sans dessiner une seule flèche : on compare des chemins.',
    's:lettres': 'Lagrange était fier d’avoir écrit un grand livre sur le mouvement sans aucun dessin : rien que des lettres et des calculs.'
  });
  de('g:jenner', {
    's:vaccin': 'Edward Jenner savait que les fermières qui trayaient les vaches échappaient souvent à la variole. Vaccin vient du mot latin pour vache.',
    'j:jeu-sante': 'Edward Jenner a montré qu’on peut préparer le corps avant la maladie. Chez le docteur, un vaccin fait encore cela.'
  });
  de('g:gauss', {
    's:generale': 'Gauss a montré qu’on peut mesurer la courbure d’une surface sans en sortir. Einstein a eu besoin de cette idée.',
    's:complexes': 'Gauss a montré les nombres complexes comme des points sur une carte. Alors, multiplier devient tourner.'
  });
  de('g:faraday', {
    's:aimants': 'Faraday versait de la limaille de fer autour d’un aimant : les grains dessinaient des lignes que personne ne voyait avant.',
    'c:aimant': 'Faraday a plongé un aimant dans une bobine de fil : du courant passait, mais seulement quand l’aimant bougeait.',
    'j:jeu-circuits': 'Faraday a fabriqué du courant en bougeant un aimant. L’électricité d’une guirlande vient souvent de là.'
  });
  de('g:darwin', {
    's:becs': 'Aux îles Galápagos, Darwin a ramassé des oiseaux aux becs différents. À Londres, on lui a appris qu’ils étaient proches parents.',
    's:generations': 'Darwin a observé les éleveurs de pigeons, qui choisissent leurs oiseaux. La nature trie aussi, mais personne ne choisit.',
    's:cousins': 'Darwin a écrit que nous avons des ancêtres communs avec les grands singes. Des journaux se sont moqués, en le dessinant en singe.',
    'j:jeu-vivant': 'Darwin a voyagé cinq ans autour du monde, en notant plantes et bêtes. Il a ensuite réfléchi plus de vingt ans avant de publier.'
  });
  de('g:galois', {
    's:groupe': 'Galois a regardé comment on peut échanger les solutions d’une équation sans rien casser. Il a appelé cela un groupe.',
    'j:jeu-logique': 'Galois ne cherchait pas seulement la réponse, mais pourquoi un problème résiste. Devant une énigme, cela aide beaucoup.'
  });
  de('g:mendel', {
    's:pois': 'Mendel a fait pousser des milliers de pois dans le jardin de son monastère, et il a compté : trois ronds pour un ridé, environ.',
    'j:jeu-potager': 'Mendel travaillait dans un potager : il mariait des pois entre eux, semait leurs graines, et notait tout.'
  });
  de('g:riemann', {
    's:generale': 'Riemann a imaginé des espaces courbes, sans savoir à quoi ils serviraient. Soixante ans après, Einstein en a eu besoin.'
  });
  de('g:maxwell', {
    's:aimants': 'Maxwell a réuni les aimants et l’électricité dans les mêmes règles : l’un ne va pas sans l’autre.',
    'j:jeu-lumiere': 'Maxwell a compris ce qu’est la lumière. Il a aussi montré une photo en couleurs faite avec du rouge, du vert et du bleu.'
  });
  de('g:dedekind', {
    's:anneau': 'Dedekind a étudié des familles de nombres où l’on peut ajouter et multiplier sans en sortir : on les appelle des anneaux.',
    's:groupe': 'Dedekind a été l’un des premiers professeurs à expliquer les groupes de Galois à ses étudiants.'
  });
  de('g:einstein', {
    's:restreinte': 'À seize ans, Einstein se demandait ce qu’il verrait en courant à côté d’un rayon de lumière. Dix ans plus tard, il a répondu.',
    's:generale': 'Einstein a pensé à quelqu’un en chute libre : il ne sent plus son poids. Sa théorie de la gravité est partie de là.',
    'c:trou-noir': 'Les calculs d’Einstein annonçaient les trous noirs, mais lui-même n’y croyait pas. En 2019, on a montré l’image de l’un d’eux.'
  });
  de('g:noether', {
    's:anneau': 'Emmy Noether a gardé seulement les règles utiles des anneaux. Une seule preuve sert alors pour les nombres et pour les lettres.',
    's:action': 'Emmy Noether l’a prouvé avec l’action : si les lois sont les mêmes hier et demain, l’énergie ne se perd pas.'
  });
  de('c:flocon', {
    'g:noether': 'Tourne un flocon d’un sixième de tour, il a l’air pareil : c’est une symétrie. Emmy Noether a montré que d’autres symétries cachent des lois.'
  });
  de('g:franklin', {
    's:adn': 'Sur une image aux rayons X du laboratoire de Rosalind Franklin, des taches font une croix : la marque d’une forme en hélice.',
    'j:jeu-vivant': 'Rosalind Franklin a cherché la forme de choses bien trop petites pour l’œil : le plan de la vie, puis des virus.'
  });
  de('g:mirzakhani', {
    's:generale': 'Maryam Mirzakhani dessinait des surfaces courbes sur de grandes feuilles, par terre. L’espace-temps d’Einstein est courbe, lui aussi.',
    'j:jeu-formes': 'Maryam Mirzakhani étudiait des formes à trous, comme une bouée ou un bretzel, et les chemins qu’on peut y suivre.'
  });
  de('g:haytham', {
    'c:lumiere': 'Ibn al-Haytham a regardé la lumière entrer dans une pièce sombre par un petit trou : elle va tout droit.',
    'j:jeu-lumiere': 'Des savants croyaient que l’œil lançait des rayons. Ibn al-Haytham a montré l’inverse : la lumière vient à toi, comme celle du phare.'
  });
  de('g:copernic', {
    'c:soleil': 'Copernic a osé mettre le Soleil au centre, et la Terre en voyage. Son grand livre est sorti l’année de sa mort.',
    'j:jeu-planetes': 'Pour Copernic, la Terre est une planète comme les autres. En mission, tu la verras à sa place, la troisième.'
  });
  de('g:tycho', {
    'j:jeu-planetes': 'Tycho Brahe suivait les planètes à l’œil nu, avec d’immenses instruments : la lunette n’existait pas encore pour regarder le ciel.'
  });
  de('g:rontgen', {
    'c:squelette': 'Röntgen a montré les os de la main de sa femme avec ses rayons : on voyait le squelette des doigts, et la bague.',
    'j:jeu-3d-corps': 'Quand un docteur veut voir un os cassé, il se sert encore des rayons de Röntgen : un voyage dans le corps, sans l’ouvrir.'
  });
  de('g:tesla', {
    'c:courant': 'Les moteurs de Tesla marchent avec un courant qui change de sens sans arrêt. C’est lui qui arrive dans nos maisons.',
    'j:jeu-circuits': 'Tesla a aidé à éclairer des villes entières. Dans l’atelier, une petite pile suffit, et elle est sans danger.'
  });
  de('g:maathai', {
    'c:arbres': 'Wangari Maathai plantait des arbres pour garder la terre et l’eau. Sous le sol, les racines travaillent avec des champignons.',
    'j:jeu-foret': 'Enfant, Wangari Maathai aimait un grand figuier près d’un ruisseau. Une fois l’arbre coupé, le ruisseau a séché.',
    'j:jeu-gardiens': 'Wangari Maathai racontait le colibri qui porte des gouttes d’eau vers la forêt en feu : il fait ce qu’il peut, et toi ?'
  });
  de('g:euclide', {
    'j:jeu-formes': 'Euclide commence son grand livre par un triangle aux trois côtés égaux, tracé à l’aide de deux cercles. À toi d’essayer !',
    'j:jeu-3d-cubes': 'Le grand livre d’Euclide se termine par cinq solides parfaits. Le cube, avec ses six carrés, en fait partie.'
  });
  de('g:liuhui', {
    'j:jeu-formes': 'Liu Hui a mis dans un cercle une figure à six côtés, puis douze, puis vingt-quatre : elle finit par presque le remplir.',
    'j:jeu-mesures': 'Liu Hui a expliqué comment trouver la hauteur d’une île sans y aller, en visant avec deux perches bien droites.'
  });
  de('g:gehong', {
    'j:jeu-sante': 'Ge Hong a écrit un livre de soins facile à emporter, pour ceux qui vivaient loin des médecins.',
    'j:jeu-potager': 'Ge Hong notait des remèdes faits avec des plantes. Une plante peut soigner ou empoisonner : on demande toujours à un grand.'
  });
  de('g:hypatie', {
    'j:jeu-formes': 'Hypatie expliquait un livre difficile sur les formes qu’on obtient en coupant un cône : le cercle, l’ovale, et d’autres courbes.',
    'j:jeu-logique': 'Hypatie enseignait les maths et la philosophie : dans les deux, on part de ce qui est sûr, et l’on avance pas à pas.'
  });
  de('g:zu', {
    'j:jeu-formes': 'Zu Chongzhi a cherché combien de fois la largeur d’un cercle tient dans son tour : un peu plus de trois fois.',
    'j:jeu-calendrier': 'Zu Chongzhi a calculé un calendrier plus fidèle au ciel. On ne l’a adopté qu’après sa mort.'
  });
  de('g:hildegarde', {
    'j:jeu-melodies': 'Hildegarde de Bingen a écrit des mélodies qui montent très haut. On les chante encore, presque neuf cents ans après.',
    'j:jeu-potager': 'Hildegarde de Bingen a décrit plus de deux cents plantes. Certaines, comme le fenouil, poussent dans nos potagers.'
  });
  de('g:jazari', {
    'j:jeu-engrenages': 'Al-Jazari faisait bouger ses machines avec de l’eau et des roues dentées, et il expliquait dans son livre comment les refaire.',
    'j:jeu-horloge': 'L’horloge d’Al-Jazari avait la forme d’un éléphant : toutes les demi-heures, ses petits personnages se mettaient à bouger.'
  });
  de('g:fibonacci', {
    'j:jeu-monnaie': 'Le père de Fibonacci travaillait avec les marchands. Son livre montre comment compter des prix et changer de monnaie.',
    'j:jeu-train': 'Un, un, deux, trois, cinq, huit… Dans la suite de Fibonacci, chaque nombre réunit les deux d’avant, comme des wagons.'
  });
  de('g:bach', {
    'j:partitions': 'Bach a écrit de petites pièces pour apprendre le clavier à son fils. On les donne encore à ceux qui débutent au piano.',
    'j:jeu-melodies': 'Chez Bach, une mélodie commence, puis une autre voix la reprend un peu plus tard : elles ont l’air de se courir après.'
  });
  de('g:haydn', {
    'j:jeu-orchestre': 'Dans une symphonie de Haydn, tout est doux, et soudain l’orchestre entier frappe un grand coup. On l’appelle « La Surprise ».'
  });
  de('g:mozart', {
    'j:jeu-orchestre': 'Mozart a écrit sa première symphonie à huit ans. Elle est pour des violons et leurs cousins, deux hautbois et deux cors.',
    'j:partitions': 'Mozart a inventé douze variations sur « Ah ! vous dirai-je, maman », un air tout simple à jouer au piano.'
  });
  de('g:hokusai', {
    'j:jeu-dessin': 'Hokusai disait dessiner depuis l’âge de six ans. Il a rempli des carnets entiers de gens, d’oiseaux et de vagues.',
    'j:jeu-artistes': 'Pour La Grande Vague, Hokusai s’est servi d’un bleu tout nouveau au Japon. Une seule couleur peut changer une image.',
    'j:jeu-musee': 'La Grande Vague de Hokusai cache trois bateaux, pleins de gens qui s’accrochent. Cherche-les au musée.'
  });
  de('g:beethoven', {
    'j:partitions': 'L’Hymne à la joie de Beethoven avance presque toujours par notes voisines : c’est un bel air pour débuter au piano.',
    'j:jeu-orchestre': 'Dans sa neuvième symphonie, Beethoven fait entrer des chanteurs avec l’orchestre : c’est l’Hymne à la joie.'
  });
  de('g:babbage', {
    'j:jeu-engrenages': 'Babbage voulait calculer avec des roues dentées : à chaque tour complet, une roue fait avancer celle d’à côté.'
  });
  de('g:hiroshige', {
    'j:jeu-artistes': 'Hiroshige a dessiné un pont sous une averse. Van Gogh l’a recopié à la peinture, pour apprendre : à toi d’essayer.',
    'j:jeu-dessin': 'Hiroshige montre la pluie avec de fins traits penchés. Quelques lignes suffisent pour dire le temps qu’il fait.'
  });
  de('g:anning', {
    'j:jeu-3d-dinos': 'Mary Anning cherchait des fossiles quand les tempêtes avaient fait tomber un bout de falaise. Des musées gardent ses trouvailles.'
  });
  de('g:ada', {
    'j:jeu-robot': 'Ada Lovelace a écrit, étape par étape, ce qu’une machine devrait faire. Ton robot aussi attend ses ordres dans le bon ordre.',
    'j:jeu-atelier-robot': 'Babbage dessinait les roues, Ada Lovelace écrivait le programme. À l’atelier du robot, tu fais les deux métiers.',
    'j:jeu-codes': 'Ada Lovelace a compris qu’un nombre peut remplacer autre chose, comme une note de musique. Un code fait cela aussi.'
  });
  de('g:clara', {
    'j:partitions': 'Clara Schumann jouait en concert sans partition, et cela étonnait le public. Pour apprendre un morceau, il faut d’abord le lire.',
    'j:jeu-solfege': 'Clara Schumann a appris la musique toute petite avec son père, et elle écrivait déjà ses propres morceaux avant douze ans.'
  });
  de('g:tchaikovski', {
    'j:jeu-spectacle': 'Casse-Noisette, de Tchaïkovski, se passe un soir de Noël : beaucoup d’enfants découvrent la danse avec ce spectacle.',
    'j:jeu-danse': 'Tchaïkovski a écrit la musique du Lac des cygnes : les danseuses y bougent les bras comme des ailes.',
    'j:jeu-orchestre': 'Le célesta de Tchaïkovski a l’air d’un petit piano, mais ses marteaux frappent des lames de métal : on dirait des clochettes.'
  });
  de('g:becquerel', {
    'j:jeu-matiere': 'Becquerel avait rangé son uranium dans un tiroir, avec une plaque photo. Sans aucune lumière, la plaque a été marquée !'
  });
  de('g:vangogh', {
    'j:jeu-artistes': 'Van Gogh posait sa peinture en traits épais, que l’on voit encore. À l’atelier, laisse voir tes coups de pinceau.',
    'j:jeu-couleurs': 'Van Gogh mettait du bleu près de l’orange, du jaune près du violet : côte à côte, ces couleurs ont l’air plus vives.',
    'j:jeu-musee': 'Van Gogh a peint une nuit pleine d’étoiles en pensant au ciel vu de sa fenêtre. Le vrai et l’inventé s’y mélangent.'
  });
  de('g:debussy', {
    'j:jeu-orchestre': 'Dans La Mer, Debussy donne les vagues aux violons et aux harpes : chaque instrument est comme une couleur.',
    'j:jeu-melodies': 'À Paris, en 1889, Debussy a écouté des musiciens venus de Java. Il n’a jamais oublié ces sons nouveaux.'
  });
  de('g:curie', {
    'j:jeu-matiere': 'Marie Curie a trié des tonnes de roche pour en tirer une toute petite pincée de radium. Séparer la matière demande de la patience !'
  });
  de('g:ramanujan', {
    'j:jeu-calcul': 'On disait que chaque nombre était un ami de Ramanujan. En calculant souvent, toi aussi, tu en reconnaîtras.',
    'j:jeu-tables': 'Ramanujan cherchait des surprises dans les nombres. La table de neuf en a une : ajoute les chiffres de dix-huit, ou de vingt-sept !'
  });
  de('g:frida', {
    'j:jeu-artistes': 'Frida Kahlo a souvent peint son propre visage, celui qu’elle connaissait le mieux. Prends un miroir, et commence par le tien.',
    'j:jeu-emotions': 'Frida Kahlo a peint sa douleur au lieu de la cacher. Un dessin peut dire ce qu’on n’arrive pas à raconter.',
    'j:jeu-musee': 'Frida Kahlo se peint avec des singes, des fleurs, des robes du Mexique. Devant un tableau, demande-toi ce que chaque chose raconte.'
  });
  de('g:turing', {
    'j:jeu-codes': 'Pendant la guerre, Alan Turing a aidé à lire les messages secrets d’une machine appelée Enigma.',
    'j:jeu-robot': 'Turing a imaginé une machine toute simple : elle lit une case, écrit, puis avance d’un pas. Elle obéit, comme ton robot.',
    'j:jeu-internet': 'Turing se demandait si une machine pourrait se faire passer pour une personne. Sur internet, il faut parfois se le demander.'
  });
  de('g:katherine', {
    'j:jeu-3d-fusee': 'Katherine Johnson calculait le chemin des capsules : il faut savoir où elles retomberont avant même de les lancer.',
    'j:jeu-calcul': 'Petite, Katherine Johnson comptait tout : les pas, les marches, les assiettes. Plus tard, elle a calculé pour des astronautes.'
  });
  de('g:tu', {
    'j:jeu-sante': 'Tu Youyou et ses collègues ont pris eux-mêmes le nouveau médicament avant les malades, pour vérifier qu’il n’était pas dangereux.',
    'j:jeu-potager': 'Tu Youyou a trouvé son médicament dans une plante, l’armoise annuelle. D’autres remèdes ont commencé dans une feuille ou une écorce.'
  });
  de('g:makeba', {
    'j:jeu-danse': '« Pata Pata », la chanson de Miriam Makeba, porte le nom d’une danse d’Afrique du Sud. Difficile de rester assis !',
    'j:jeu-langues': 'Miriam Makeba chantait en xhosa, en zoulou, en anglais et dans d’autres langues : chacune a sa propre musique.'
  });
  de('g:nina', {
    'j:jeu-melodies': 'Dans une chanson de jazz, Nina Simone glissait un passage à la manière de Bach : une mélodie peut changer de maison.',
    'j:partitions': 'Enfant, Nina Simone apprenait Bach au piano, et rêvait d’être pianiste de concert. On l’entend encore dans ses chansons.'
  });
  de('c:soustraction', {
    's:reunir': 'Soustraire défait ce que réunir a fait : trois et deux font cinq, et si l’on en ôte deux, il en reste trois.'
  });
  de('c:x2', {
    's:partager': 'Multiplier par deux, c’est donner autant à deux amis. Partager en deux fait le chemin dans l’autre sens.'
  });
  de('c:levier', {
    's:pousser': 'Avec un levier, une petite poussée soulève lourd. Sans lui, il faudrait pousser beaucoup plus fort.'
  });
  /* ---------- un essai, une question, un regard, un récit ---------- */
  de('f:verres', {
    's:aigu': 'Un verre plein est plus lourd à remuer qu’un verre vide : tape dessus, il tremble plus lentement et sonne plus grave.',
    'n:verre': 'Deux verres, deux notes. Ajoute l’eau goutte à goutte, et tu peux accorder tout un carillon.'
  });
  de('f:bouteille', {
    's:trembler': 'Souffle sur le goulot : ce n’est pas le verre qui chante, c’est l’air dans la bouteille qui tremble.',
    'n:bouteille': 'Souffler donne une note au hasard. Avec juste ce qu’il faut d’eau, la bouteille donne la note que tu veux.'
  });
  de('f:do', {
    's:octaves': 'Cherche des do dans ta maison, des petits et des grands : d’un do au suivant, le tremblement va deux fois plus vite.',
    'j:jeu-son': 'Un petit do et un grand do ont un air de famille. Au labo des sons, tu vois pourquoi : l’un tremble deux fois plus vite.'
  });
  de('f:elastique', {
    's:aigu': 'Raccourcis l’élastique avec un doigt : il tremble plus vite, et sa voix devient aiguë.',
    'n:corde': 'Des élastiques sur une boîte font une drôle de guitare. Avec une corde tendue et mesurée, elle joue juste.'
  });
  de('f:regle', {
    's:hertz': 'Une règle qui dépasse beaucoup se balance à vue d’œil. Raccourcis-la : trop rapide pour compter, elle se mesure en hertz.',
    'j:jeu-son': 'Au bord de la table, la règle tremble trop vite pour ton œil. Le labo des sons te laisse la regarder de tout près.'
  });
  de('f:cloche', {
    's:voyage': 'Le chant de la cuillère monte par la ficelle jusqu’à ton oreille : le son voyage aussi dans ce qui est solide.',
    'j:jeu-son': 'Une cuillère pendue à une ficelle chante plusieurs notes à la fois. Au labo, tu cherches les sons cachés dans un son.'
  });
  de('f:table', {
    's:voyage': 'Colle l’oreille à la table et gratte tout au bout : le bois reste là, seule la bousculade le traverse.'
  });
  de('f:nez', {
    's:trembler': 'Chante « mmm », puis bouche ton nez : l’air ne passe plus, ta gorge cesse de trembler, et le son s’arrête.',
    'j:jeu-son': 'Nez bouché, nez libre : ta voix change. Au labo, compare aussi les voix entre elles, de la plus grave à la plus aiguë.'
  });
  de('f:boites', {
    's:fort': 'Secoue les boîtes : l’une sonne fort, l’autre aigu. Un petit bruit aigu et un gros bruit grave, cela existe aussi.',
    'j:jeu-orchestre': 'Reconnaître une boîte à son bruit, ou une flûte à sa voix : c’est la même oreille qui travaille, sans les yeux.'
  });
  de('f:peigne', {
    's:trembler': 'Ta voix fait trembler le papier du peigne, et cela chatouille les lèvres : un son, on peut aussi le sentir.',
    'j:jeu-son': 'Le peigne ajoute un bourdonnement à ta voix. Au labo, tu vois la différence entre un son pur, une note et un bruit.'
  });
  de('f:paille', {
    's:aigu': 'Coupe la paille bout par bout en soufflant : l’air y tremble de plus en plus vite, et le son grimpe.',
    'n:paille': 'Une paille coupée en pointe couine comme un canard. Plusieurs pailles de longueurs bien choisies font une gamme.'
  });
  de('f:oreilles', {
    's:voyage': 'Un bruit à droite touche d’abord l’oreille droite : le son met un tout petit instant de plus pour atteindre l’autre.',
    'j:jeu-corps': 'Tes deux oreilles comparent pour dire d’où vient un bruit. Tes deux yeux comparent aussi, pour dire si c’est loin.'
  });
  de('f:feuille', {
    's:fort': 'Agite la feuille doucement, puis fort : de petites vagues d’air, puis de grandes. Déchire-la vite, et le son devient plus aigu.',
    'j:jeu-carnet-musique': 'Froisser, tapoter, déchirer : une feuille fait plein de sons. Choisis un ordre, note-le, et tu as écrit une musique.'
  });
  de('f:riz', {
    's:trembler': 'Crie près du film tendu, sans le toucher : le riz saute. L’air a tremblé, et il a fait trembler le film.',
    'j:jeu-son': 'Les grains sautent parce que l’air tremble, mais l’air ne se voit pas. Le labo te dessine cette onde invisible.'
  });
  de('f:orage-mains', {
    's:fort': 'Un doigt, puis deux, puis toute la main : la petite pluie devient averse. Plus on tape fort, plus les vagues du son sont hautes.',
    'j:jeu-orchestre': 'Tout doucement, puis fort, puis doucement : un chef d’orchestre demande la même chose à ses musiciens, avec les bras.'
  });
  de('f:eclair', {
    's:vitesse': 'L’éclair et le tonnerre partent ensemble, mais la lumière gagne la course, et de très loin.',
    'j:jeu-meteo': 'Compte les secondes entre l’éclair et le tonnerre, divise par trois : tu sais à peu près à combien de kilomètres est l’orage.'
  });
  de('f:ombre', {
    's:ombre': 'Ton ombre dehors, l’ombre du chat sur le mur : chaque fois, il y a une lumière, et quelqu’un devant.',
    'j:jeu-lumiere': 'Marque ton ombre à la craie, reviens une heure après : elle a tourné. Dans le jeu du phare, c’est toi qui bouges la lumière.'
  });
  de('f:carre', {
    's:quimange': 'Dans un carré d’herbe, une limace mange une feuille, une araignée attend une mouche : c’est le menu du pré, en tout petit.',
    'j:jeu-microscope': 'Dans un carré d’herbe, tes yeux trouvent des fourmis. Le microscope y trouverait une foule d’êtres bien plus petits.'
  });
  de('f:regle-doigts', {
    's:frotter': 'La règle glisse sur un doigt et accroche sur l’autre, puis ils échangent : c’est le frottement qui mène le jeu.',
    'j:jeu-ponts': 'La règle tient quand elle pèse autant à gauche qu’à droite de tes doigts. Un pont aussi doit trouver son équilibre.'
  });
  de('f:cuillere', {
    's:miroir': 'Une cuillère est un miroir courbé. La lumière y rebondit comme sur un miroir plat, mais chaque endroit la renvoie ailleurs.',
    'j:jeu-lumiere': 'Dans le creux d’une cuillère, les rayons se croisent et te mettent la tête en bas. Au phare, suis un rayon qui rebondit.'
  });
  de('f:piece', {
    's:refraction': 'Verse de l’eau, et la pièce cachée revient : sa lumière se plie en sortant de l’eau, et arrive jusqu’à ton œil.',
    'j:jeu-lumiere': 'La lumière de la pièce tourne en sortant de l’eau. Au phare, tu suis un rayon, et tu vois où il change de route.'
  });
  de('f:metal', {
    's:froid': 'Le métal semble glacé, et pourtant il est à la température de la pièce : c’est la chaleur de ta main qui file.',
    'j:jeu-matiere': 'Bois ou métal, lequel est le plus froid ? Ta main se trompe, le thermomètre non : un petit savant vérifie.'
  });
  de('f:glacon', {
    's:pull': 'Habille un glaçon d’une chaussette : il fond moins vite, car la laine freine la chaleur qui veut entrer.',
    'j:jeu-matiere': 'Un glaçon dans une chaussette tient plus longtemps. Au labo, fais fondre et geler sans mouiller la cuisine.'
  });
  de('f:code', {
    's:machine': 'Dans le code de César, un A donne toujours la même lettre. C’est une machine : la même chose entre, la même chose sort.',
    'j:jeu-codes': 'César décalait ses lettres : une fois la ruse connue, on lit tout. À l’agence, d’autres codes résistent bien mieux.'
  });
  de('f:zzz', {
    's:trembler': 'Dis « sss », puis « zzz », une main sur la gorge : quand le son tremble, tu le sens du bout des doigts.',
    'j:jeu-moulin': 'Poisson ou poison ? Une gorge qui tremble, et le mot change. Au moulin, un seul son transforme tout.'
  });
  de('f:coeur', {
    's:pouls': 'Compte ton cœur au calme, puis après avoir sauté : tes muscles réclament de l’oxygène, et il accélère.',
    'j:jeu-corps': 'Compte ton cœur assis, puis après vingt sauts. Ce moteur règle sa vitesse tout seul, sans que tu lui demandes.'
  });
  de('f:reflexe', {
    's:vitesse': 'Plus la règle tombe longtemps, plus elle va vite. L’endroit où tu l’attrapes dit donc combien de temps tu as mis.',
    'j:jeu-gazette': 'Attrape la règle dix fois : jamais le même résultat. La gazette t’apprend à trouver le nombre qui résume tout.'
  });
  de('f:pomme', {
    's:fleurfruit': 'En coupant la pomme, tu retrouves le cœur de la fleur : cinq petites chambres, avec les pépins dedans.',
    'j:jeu-potager': 'Les pépins de l’étoile sont des graines. Au potager aussi, coupe une tomate ou une courgette : elles ont les leurs.'
  });
  de('f:raisins', {
    's:fleches': 'Les bulles tirent le raisin vers le haut, son poids le tire vers le bas : la plus grande flèche décide s’il monte ou s’il coule.',
    'x:oeuf': 'Des bulles portent le raisin, du sel aide l’eau à porter l’œuf : deux façons de faire remonter ce qui coule.'
  });
  de('f:plan', {
    's:proportion': 'Ton lit est deux fois plus long que ta table ? Sur le plan aussi. Si tout rapetisse pareil, le plan est juste.',
    'j:jeu-tresor': 'Dessine ta chambre vue du plafond, cache un jouet, marque une croix : tu viens de faire une carte au trésor.'
  });
  de('f:romain', {
    's:echange': 'Pour écrire trente, un Romain traçait trois fois la lettre du dix. Nous écrivons un trois, à la place des dizaines.',
    'j:jeu-histoire': 'Sur de vieux bâtiments, la date est écrite avec des lettres romaines. Qui sait les lire voyage dans le temps.'
  });
  de('f:bourgeon', {
    's:graine': 'Un bourgeon et une graine gardent de petites feuilles bien pliées, en attendant que le moment soit bon.',
    'j:jeu-foret': 'Mets une branche dans un vase, et les feuilles sortent du bourgeon. Au printemps, toute la forêt fait cela.'
  });
  de('f:ombre-courte', {
    's:ombre': 'Tiens une lampe juste au-dessus d’un jouet : son ombre est toute petite. À midi en juin, le Soleil fait presque cela avec toi.',
    'j:jeu-lumiere': 'En juin, à midi, le Soleil est haut et ton ombre courte. Avec une lumière que tu déplaces, tu comprends pourquoi.'
  });
  de('f:ombre-longue', {
    's:ombre': 'Baisse la lampe au ras de la table : l’ombre du jouet s’étire. En décembre, le Soleil bas fait de toi un géant.',
    'j:jeu-lumiere': 'En décembre, le Soleil reste bas, et ton ombre s’allonge sur la route. Une lampe posée par terre fait pareil.'
  });
  de('f:marche', {
    'j:jeu-rythmes': 'Tes pieds suivent la musique sans y penser. Au carnaval, ce sont tes doigts qui doivent tenir le rythme.'
  });
  de('f:silence', {
    'j:jeu-spectacle': 'Avant la première note d’un concert, toute la salle se tait. Écoute bien ce silence : il est plein de petits bruits.'
  });
  de('f:prenom', {
    'j:jeu-moulin': 'Ton prénom se frappe dans les mains, un coup par syllabe. Au moulin, les syllabes se mélangent pour faire des mots.'
  });
  de('f:batterie', {
    'j:jeu-instruments': 'Poitrine pour le grave, mains pour le sec : une vraie batterie partage le travail pareil, entre grosse caisse et caisse claire.'
  });
  de('f:humeurs', {
    'j:jeu-emotions': 'Chante le même air, triste puis en colère : ta voix dit l’émotion, même si les paroles ne changent pas.'
  });
  de('f:berceuse', {
    'j:jeu-melodies': 'Une berceuse tient avec peu de notes, lentes et répétées. Avec la boîte à mélodies, invente la tienne.'
  });
  de('f:fete', {
    'j:jeu-instruments': 'Une casserole fait un tambour, un bocal de riz fait des maracas. Au kiosque, écoute les vrais, puis choisis le tien.'
  });
  de('f:oiseaux', {
    'j:jeu-foret': 'Un oiseau s’entend souvent avant de se montrer. En forêt, un bon détective ouvre d’abord ses oreilles.'
  });
  de('f:lune', {
    'j:jeu-planetes': 'Un croissant ce soir, une moitié dans quelques jours : la Lune tourne autour de nous, et l’on voit plus ou moins son côté éclairé.'
  });
  de('f:arbre', {
    'j:jeu-foret': 'Mesure le tour du tronc, et tu devines l’âge de l’arbre. En forêt, ses feuilles et son écorce te disent aussi son nom.'
  });
  de('f:angle', {
    'j:jeu-formes': 'Livre, porte, fenêtre : la maison est pleine d’angles droits. Un carré en a quatre, un triangle jamais plus d’un.'
  });
  de('f:verre-haut', {
    'j:jeu-mesures': 'Un verre haut et fin trompe l’œil. Un verre gradué, lui, ne se laisse pas impressionner : il mesure.'
  });
  de('f:trente', {
    'j:jeu-horloge': 'Trente secondes, c’est une demi-minute : l’aiguille des secondes fait la moitié du tour, celle des heures ne bouge presque pas.'
  });
  de('f:plis', {
    'j:jeu-tables': 'Un pli fait deux épaisseurs, deux plis quatre, trois plis huit : c’est la table de deux qui s’emballe.'
  });
  de('f:mobius', {
    'j:jeu-flocons': 'Un demi-tour avant de coller, quelques plis avant de découper : un petit geste, et le papier fait une surprise.'
  });
  de('f:merci', {
    'j:jeu-langues': 'Danke, gracias, thank you : un seul mot appris, et l’autre sourit déjà. À l’école des langues, il y en a d’autres.'
  });
  de('f:virelangue', {
    'j:jeu-lecture': '« Un chasseur sachant chasser » : ta langue se mélange entre deux sons voisins. Pour lire, ton oreille doit bien les séparer.'
  });
  de('f:frottage', {
    'j:jeu-artistes': 'Le peintre Max Ernst frottait son crayon sur un vieux plancher, et il y voyait des bêtes et des paysages. Et toi, que vois-tu ?'
  });
  de('f:visage', {
    'j:jeu-dessin': 'Les yeux sont à peu près au milieu de la tête, pas tout en haut. Mesure avec ton crayon, et ton dessin change d’un coup.'
  });
  de('f:aveugle', {
    'j:jeu-dessin': 'Dessiner sans voir sa feuille oblige à bien regarder son modèle : c’est la moitié du travail d’un dessinateur.'
  });
  de('f:tache', {
    'j:jeu-pixel': 'Plie la tache : les deux côtés sont pareils. Avec des carreaux, on compte les cases jusqu’au pli, et l’on fait la même chose.'
  });
  de('f:macher', {
    'j:jeu-corps': 'Pose les doigts sur tes joues et mâche : le muscle gonfle et tire l’os. Sans muscles, le squelette ne bougerait pas.'
  });
  de('f:equilibre', {
    'j:jeu-karate': 'Sur un pied, fixe un point devant toi : tu tiens mieux. Au dojo, bien se tenir est la première leçon.'
  });
  de('f:beurre', {
    'j:jeu-ferme': 'Secoue longtemps de la crème, et voilà du beurre. La crème vient du lait, et le lait vient de la vache.'
  });
  de('f:avant', {
    'j:jeu-frise': 'Une personne âgée te raconte son école. Sur la frise du monde, toute sa vie tient dans un tout petit bout.'
  });
  de('f:mot', {
    'j:jeu-emotions': 'Un mot gentil trouvé dans une poche, et un visage change. Sais-tu nommer ce que l’autre ressent ?'
  });
  de('f:moment', {
    'j:jeu-philo': 'Chacun raconte son bon moment, et ils sont tous différents. Alors, qu’est-ce qui rend heureux ?'
  });
  de('f:jeu', {
    'j:jeu-ludotheque': 'Jouer au jeu préféré de l’autre, c’est apprendre ses règles. À la ludothèque, trouvez-en un nouveau pour vous deux.'
  });
  de('f:raconte-do', {
    'j:jeu-solfege': 'Le do a son nom, et une histoire à raconter. Il a aussi sa place sur les lignes, comme un oiseau sur un fil.'
  });
  de('f:raconte-wombat', {
    'j:jeu-tour-du-monde': 'Le wombat vit en Australie, où Noël tombe en plein été. Autre pays, autres bêtes, autre fête !'
  });
  de('f:raconte-blague', {
    'j:jeu-moulin': 'Beaucoup de blagues cachent un mot à deux sens. Au moulin, tu apprends à retourner les mots dans tous les sens.'
  });
  de('f:voeux', {
    'j:jeu-langues': '« Bonne année » change de sons d’un pays à l’autre, et parfois même de jour. Apprends à le dire à quelqu’un.'
  });
  de('f:orion', {
    'j:jeu-planetes': 'Les trois étoiles ont l’air de se donner la main. En vrai, elles sont très loin l’une de l’autre : on ne le voit pas d’ici.'
  });
  de('f:bissextile', {
    'j:jeu-calendrier': 'Qui est né un 29 février attend souvent quatre ans pour fêter le vrai jour. Cherche-le sur la ronde du temps.'
  });
  de('f:perseides', {
    'j:jeu-planetes': 'Une étoile filante n’est pas une étoile : c’est une poussière de l’espace, souvent toute petite, qui brille en traversant l’air.'
  });
  de('f:automne', {
    'j:jeu-foret': 'Une feuille tombée garde sa forme et ses nervures. C’est comme une carte d’identité : elle dit le nom de l’arbre.'
  });
  de('f:flocon', {
    'j:jeu-flocons': 'Pour un flocon de papier, on plie en six : un seul coup de ciseaux, et les six branches sont pareilles.'
  });
  de('x:chute', {
    'j:jeu-aeroport': 'La feuille à plat est freinée par l’air. L’avion, lui, se sert de l’air : ses ailes s’appuient dessus.'
  });
  de('x:verre', {
    'j:jeu-matiere': 'Dans le verre « vide », il y a de l’air, et il prend de la place. L’air est une matière, même si on ne le voit pas.'
  });
  de('x:poivre', {
    'j:jeu-matiere': 'L’eau a comme une peau très fine, et le savon l’affaiblit. Au labo, les autres matières ont aussi leurs surprises.'
  });
  de('x:bateau', {
    'j:jeu-3d-chantier': 'En boule, la pâte coule ; en bateau, elle flotte. Sur un chantier aussi, la forme compte autant que la matière.'
  });
  de('x:pont', {
    'j:jeu-ponts': 'Une feuille plate s’écroule, une feuille pliée porte un livre. Un bon pont tient aussi grâce à sa forme.'
  });
  de('x:arc', {
    'j:jeu-lumiere': 'Un verre d’eau, un rayon de soleil, une feuille blanche : les couleurs sortent. Au phare, un prisme fait ce travail.'
  });
  de('x:pendule', {
    'j:jeu-melodies': 'La clé se balance une fois par seconde, une corde de guitare des centaines de fois. Trop vite pour l’œil, mais l’oreille l’entend.'
  });
  de('x:telephone', {
    'j:jeu-melodies': 'Ta voix fait trembler le gobelet, puis la ficelle, puis l’oreille de l’autre. Une mélodie voyage aussi, mais dans l’air.'
  });
  de('j:jeu-aeroport', {
    'x:ballon': 'Un avion qui frotte l’air se charge, comme ton ballon. De petites tiges au bout des ailes laissent partir ces charges.'
  });
  de('x:fusee', {
    'j:jeu-3d-fusee': 'Le ballon lâche son air et file ; la fusée lâche ses gaz et monte. C’est la même poussée, en bien plus fort.'
  });
  de('x:oeuf', {
    'j:jeu-matiere': 'Un œuf coule dans l’eau du robinet et flotte dans l’eau très salée. Ça flotte ou ça coule ? Devine avant d’essayer.'
  });
  de('x:marche', {
    'j:jeu-couleurs': 'Mets de l’eau jaune d’un côté, de l’eau bleue de l’autre : elles grimpent dans le papier, se rejoignent, et font du vert.'
  });
  de('x:gaz', {
    'j:jeu-patisserie': 'Le gaz qui gonfle ton ballon gonfle aussi les gâteaux : il y a du bicarbonate dans la levure en sachet, celle des gâteaux.'
  });
  de('j:jeu-couleurs', {
    'x:chou': 'Deux peintures mélangées changent de couleur. Le jus de chou aussi, avec du citron, mais là, c’est sa matière qui change.'
  });
  de('x:sel', {
    'j:jeu-flocons': 'L’eau s’en va, et le sel se range en petits cubes. Quand l’eau gèle, elle se range aussi, mais en étoiles à six branches.'
  });
  de('x:levure', {
    'j:jeu-patisserie': 'La levure mange du sucre et lâche un gaz. Dans la pâte, ce gaz fait des bulles : ce sont les trous de ta brioche.'
  });
  de('x:haricot', {
    'j:jeu-potager': 'Un haricot arrosé, un haricot au sec : un seul se réveille. Au potager, tu retrouves la même règle.'
  });
  de('x:moisi', {
    'j:jeu-microscope': 'À l’œil, la moisissure est une tache. De tout près, c’est une petite forêt de fils très fins.'
  });
  de('n:corde', {
    'j:jeu-notes': 'Trop courte, trop longue… À l’atelier, tu déplaces ton doigt sur la corde jusqu’à ce qu’elle chante la bonne note.'
  });
  de('n:bouteille', {
    'j:jeu-notes': 'Un peu plus d’eau, et la note change. L’atelier t’aide à trouver le bon niveau, et à le marquer d’un trait.'
  });
  de('n:paille', {
    'j:jeu-notes': 'Une paille coupée trop court ne se rallonge pas ! À l’atelier, on calcule la longueur avant de prendre les ciseaux.'
  });
  de('n:regle', {
    'j:jeu-notes': 'Un centimètre de moins qui dépasse, et la règle change de note. À l’atelier, on essaie, on mesure, on recommence.'
  });
  de('n:verre', {
    'j:jeu-notes': 'Aligne tes verres, du plus vide au plus plein. À l’atelier, tu les accordes un par un pour faire un carillon.'
  });
  de('p:bateau', {
    'j:jeu-philo': 'On change une planche, puis une autre. À quel moment n’est-ce plus le même bateau ? Au carrefour, chacun défend son idée.'
  });
  de('p:sable', {
    'j:jeu-philo': 'Un château de sable s’en va avec la marée. Fallait-il quand même le construire ? On en parle au carrefour.'
  });
  de('p:reve', {
    'j:jeu-philo': 'Dans un rêve, on croit souvent que tout est vrai. Au carrefour, cherche comment tu sais que tu ne dors pas.'
  });
  de('p:caverne', {
    'j:jeu-philo': 'Platon imagine des gens qui n’ont vu que des ombres sur un mur. Au carrefour, cherche ce que tu ne connais que de loin.'
  });
  de('p:elephant', {
    'j:jeu-philo': 'L’un touche la trompe, l’autre la patte, et ils se disputent. Au carrefour, on essaie de faire le tour avant de juger.'
  });
  de('p:soleil', {
    'j:jeu-philo': 'Il s’est levé tous les matins jusqu’ici. Est-ce une preuve pour demain ? Au carrefour, on pèse le mot « toujours ».'
  });
  de('p:verifier', {
    'j:jeu-philo': 'On te l’a dit, tu l’as lu, tu l’as vu : au carrefour, on compare ces trois façons de savoir.'
  });
  de('p:revient', {
    'j:jeu-philo': 'L’hiver revient, ton anniversaire aussi. Mais toi, tu as grandi ! Au carrefour, cherche ce qui revient pareil, et ce qui a changé.'
  });
  de('p:mime', {
    'j:jeu-philo': 'Une drôle de chose, et aucun mot pour la dire. Au carrefour, on la mime, puis on se demande si l’on y pensait déjà.'
  });
  de('p:bleus', {
    'j:jeu-philo': 'Du bleu au vert, pas une seule marche. Au carrefour, pose ton trait, puis regarde où quelqu’un d’autre pose le sien.'
  });
  de('p:decoupe', {
    'j:jeu-philo': 'Une même rangée de couleurs, et trois langues qui la coupent autrement. Au carrefour, écoute deux idées, puis dis la tienne.'
  });
  de('p:crue', {
    'j:jeu-philo': 'Un fleuve monte, puis monte encore, cent ans plus tard. Au carrefour, on se demande si la première fois aide pour la suivante.'
  });
  de('p:histoire', {
    'j:jeu-philo': 'Un cercle, une flèche ou une spirale ? Au carrefour, donne une forme à l’histoire, écoute trois penseurs, puis dis ton avis.'
  });
  de('p:puits', {
    'j:jeu-philo': 'Un petit va tomber dans un puits, et tout le monde court l’aider. Pourquoi ? Au carrefour, on cherche d’où vient cet élan.'
  });
  de('p:eau', {
    'j:jeu-philo': 'Pour défaire un nœud, tirer plus fort le serre. Au carrefour, on se demande quand agir, et quand laisser faire.'
  });
  de('p:mentir', {
    'j:jeu-philo': 'Dire « j’adore ton cadeau » quand ce n’est pas vrai, est-ce gentil, ou est-ce mentir ? Au carrefour, on entend les deux avis.'
  });
  de('p:nombre', {
    'j:jeu-philo': 'Dix enfants contents, et un seul très triste : est-ce une bonne décision ? Au carrefour, compter ne suffit pas toujours.'
  });
  de('p:gateau', {
    'j:jeu-philo': 'La même part pour tous, ou une plus grande pour celui qui a très faim ? Au carrefour, coupe le gâteau et dis pourquoi.'
  });
  de('p:flute', {
    'j:jeu-philo': 'L’un sait en jouer, l’autre l’a fabriquée, le troisième n’a aucun jouet. Au carrefour, à qui donnes-tu la flûte ?'
  });
  de('p:ecole', {
    'j:jeu-philo': 'Deux enfants, et un seul a pu aller à l’école. Au carrefour, on cherche d’où vient vraiment leur différence.'
  });
  de('p:heureux', {
    'j:jeu-philo': 'Un trésor, un ami, une sieste au soleil ? Au carrefour, chacun a sa réponse, et l’on écoute celle des autres.'
  });
  de('p:ubuntu', {
    'j:jeu-philo': 'Ta langue, ton prénom, tes jeux te viennent des autres. Au carrefour, on cherche ce qui n’est qu’à toi.'
  });
  de('p:libre', {
    'j:jeu-philo': 'Fraise ou chocolat ? Tu choisis. Au carrefour, on va plus loin : pourquoi as-tu choisi celle-là ?'
  });
  de('l:corbeau', {
    'j:jeu-recits': 'Le Corbeau tient un fromage, le Renard n’a que des mots doux : entre dans la fable, et sens le piège se refermer.'
  });
  de('l:poucet', {
    'j:jeu-recits': 'Des cailloux blancs sous la lune, et le chemin se retrouve. Marche avec Poucet, puis lis ses mots, puis dis-les.'
  });
  de('l:ananse', {
    'j:jeu-recits': 'Un pot trop gros, un arbre trop haut : suis Ananse l’araignée, et découvre qui lui donne la bonne idée.'
  });
  de('l:cyclope', {
    'j:jeu-recits': 'Une grotte fermée, un géant, et une ruse : entre avec Ulysse, et trouve comment on ressort.'
  });
  de('l:singe', {
    'j:jeu-recits': 'Le Roi Singe croit avoir sauté jusqu’au bout du monde. Entre dans l’histoire, et regarde bien où il a atterri.'
  });
  de('l:alibaba', {
    'j:jeu-recits': 'Une porte de pierre, deux mots à dire. Entre avec Ali Baba, et n’oublie pas le bon mot pour ressortir !'
  });
  de('l:cosette', {
    'j:jeu-recits': 'Un seau trop lourd, un bois tout noir : marche avec Cosette, et tu liras ensuite les vrais mots de Victor Hugo.'
  });
  de('l:cyrano', {
    'j:jeu-recits': 'On se moque de son nez ? Cyrano s’en moque bien mieux lui-même. Entre en scène, et essaie ses tons un par un.'
  });
  de('m:jasmin', {
    'j:jeu-grandes-musiques': 'Une branche fleurit note après note, au-dessus d’un étang. Entre dans le jardin, et suis la flûte du doigt.'
  });
  de('m:agbadza', {
    'j:jeu-grandes-musiques': 'Douze petits cercles s’allument à tour de rôle. Entre dans la ronde, et prends la place de la cloche.'
  });
  de('m:geetham', {
    'j:jeu-grandes-musiques': 'Des lampes à huile s’allument avec le chant. Entre dans la cour, et enlève le bourdon : que reste-t-il ?'
  });
  de('m:lamma', {
    'j:jeu-grandes-musiques': 'Une cour, des lanternes, une branche de saule. Entre, et essaie de marcher sur dix temps.'
  });
  de('m:prelude', {
    'j:jeu-grandes-musiques': 'Chaque note éclaire un morceau de vitrail. Entre, joue tout ensemble, et entends ce que les perles changeaient.'
  });
  de('m:aloha', {
    'j:jeu-grandes-musiques': 'La mer se soulève avec le refrain. Entre, enlève le chœur, puis fais-le revenir.'
  });
  de('m:feuille', {
    'j:jeu-grandes-musiques': 'Les feuilles d’érable tombent à côté du pas. Entre, remets-les tout droit… et la danse s’arrête !'
  });
  de('m:etoiles', {
    'j:jeu-grandes-musiques': 'Une étoile s’allume à chaque note. Entre sous le ciel de Mozart, et dirige les gammes qui filent.'
  });
  de('m:larmes', {
    'j:jeu-grandes-musiques': 'Un rideau rouge, une grille, des gouttes qui tombent. Entre au théâtre, et écoute les silences.'
  });
  de('m:cafard', {
    'j:jeu-grandes-musiques': 'Des papiers découpés dansent au-dessus de la rue. Entre dans le défilé du petit cafard, et mène la fanfare !'
  });
  de('m:montagne', {
    'j:jeu-grandes-musiques': 'Des yeux s’allument dans le noir, de plus en plus nombreux. Entre dans la grotte sur la pointe des pieds, et guette la petite marche !'
  });
  de('m:cinquieme', {
    'j:jeu-grandes-musiques': 'Trois fenêtres étroites, une large : court, court, court, long. Entre au théâtre, et tape toi-même les quatre notes.'
  });
  de('m:clara', {
    'j:jeu-grandes-musiques': 'Un ruban de musique passe du piano au violon. Entre dans le salon de Clara, et lève la main quand la chanson change de voix.'
  });
  de('r:main', {
    'j:jeu-regards': 'Pose la main, souffle la couleur, retire la main : à l’atelier des regards, c’est le vide qui devient l’image.',
    'j:jeu-musee': 'Dans la grotte Chauvet aussi, il y a des mains sur la roche. Elles ont plus de trente mille ans, et l’on voit encore les doigts.'
  });
  de('r:dedans', {
    'j:jeu-regards': 'Dessine ton cartable avec tout ce qu’il contient, comme s’il était en verre. À l’atelier, on peint aussi ce que l’on sait.',
    'j:jeu-corps': 'Un peintre montre les arêtes du poisson sans l’ouvrir. Et toi, saurais-tu dessiner ce qu’il y a sous ta peau ?'
  });
  de('r:cote', {
    'j:jeu-regards': 'Un poisson se reconnaît de côté, un bassin vu d’en haut. À l’atelier, choisis le meilleur côté de chaque chose.',
    'j:jeu-3d-egypte': 'Sur les murs d’Égypte, le visage est de profil, mais l’œil est de face : chaque partie montre son côté le plus clair.'
  });
  de('r:vide', {
    'j:jeu-regards': 'Un fruit, et du blanc tout autour. À l’atelier, essaie de t’arrêter avant d’avoir tout rempli.'
  });
  de('r:fuite', {
    'j:jeu-regards': 'Au bout d’une longue route, les deux bords ont l’air de se toucher. À l’atelier, ce point creuse ton image.',
    'j:jeu-artistes': 'Des lignes qui courent vers un point, et l’on croit entrer dans le tableau. D’autres peintres ont choisi une image toute plate.'
  });
  de('r:lumiere', {
    'j:jeu-regards': 'Le soir, une seule lampe change toute ta chambre. À l’atelier, allume une bougie et regarde où l’ombre se pose.',
    'j:jeu-lumiere': 'Le peintre éclaire sa pomme d’un seul côté. Avec le phare, déplace la lumière, et vois l’ombre changer de place.'
  });
  de('r:motif', {
    'j:jeu-regards': 'Regarde un tapis ou un carrelage : le dessin pourrait continuer sans fin. À l’atelier, ton trait fait pareil.',
    'j:jeu-pixel': 'Quelques carreaux, toujours les mêmes, et l’on peut couvrir tout un mur : c’est ainsi que grandit une mosaïque.'
  });
  de('r:cadre', {
    'j:jeu-regards': 'Sur une photo, un arbre coupé par le bord a l’air tout près. À l’atelier, ose couper ce que tu dessines.',
    'j:jeu-musee': 'Dans La Grande Vague, la vague prend toute la place et le mont Fuji devient minuscule. Bien cadrer, c’est choisir.'
  });
  de('r:touches', {
    'j:jeu-regards': 'Pose des taches côte à côte, puis recule de trois pas. À l’atelier, c’est ton œil qui finit la peinture.',
    'j:jeu-couleurs': 'Des points rouges et jaunes bien serrés ont l’air orange, vus de loin : ton œil mélange sans pinceau.'
  });
  de('r:force', {
    'j:jeu-regards': 'Un masque n’a pas besoin de ressembler à quelqu’un pour impressionner. À l’atelier, invente un visage jamais vu.'
  });
  de('r:plusieurs', {
    'j:jeu-regards': 'Tourne autour d’une tasse : le rond du haut, l’anse, le côté. À l’atelier, mets tout cela dans un seul dessin.',
    'j:jeu-3d-cubes': 'Un cube a six faces, et tu n’en vois jamais plus de trois à la fois. Des peintres ont voulu les montrer toutes.'
  });
  de('r:essentiel', {
    'j:jeu-regards': 'Un bonhomme en cinq traits se reconnaît encore. À l’atelier, enlève un trait de plus : tient-il toujours ?',
    'j:jeu-formes': 'Un arbre, c’est un rond sur un trait ; une maison, un triangle sur un carré. Avec trois formes, on dit déjà beaucoup.'
  });
  de('r:battement', {
    'j:jeu-regards': 'Tape du doigt, vite, puis lentement. À l’atelier, c’est toi qui fais avancer la musique.'
  });
  de('r:rythme', {
    'j:jeu-regards': 'Long, court, court, long. À l’atelier, garde les notes d’un air, change leurs durées, et l’on ne le reconnaît plus.'
  });
  de('r:melodie', {
    'j:jeu-regards': 'Fredonne une chanson sans les paroles : ce qui reste, c’est la mélodie. À l’atelier, regarde-la monter et descendre.',
    'j:jeu-melodies': '« Ah ! vous dirai-je, maman » grimpe, puis redescend. Avec la boîte à mélodies, dessine ton propre chemin de notes.'
  });
  de('r:accord', {
    'j:jeu-regards': 'Une note toute seule est un peu nue. À l’atelier, mets-en trois ensemble dessous, et écoute l’air changer.'
  });
  de('r:forme', {
    'j:jeu-regards': 'Couplet, refrain, couplet, refrain : on part, puis on revient. À l’atelier, construis ce voyage toi-même.',
    'j:jeu-melodies': 'Commence par trois notes, promène-toi, puis reviens à elles : ta mélodie a maintenant un début et une fin.'
  });
  de('r:style', {
    'j:jeu-regards': 'Une chanson peut devenir une berceuse, ou une marche. À l’atelier, essaie trois habits sur le même air.'
  });
  de('j:jeu-chinois', {
    'r:vide': 'Un caractère au pinceau a besoin de blanc autour des traits. Trop d’encre, et l’on ne peut plus le lire.'
  });
  de('j:jeu-musee', {
    'r:force': 'Au musée, une tête d’Ifè a l’air d’une vraie personne. Un masque, lui, peut être inventé. Les deux sont pleins de force.',
    'r:style': 'Un tableau se reconnaît à ses coups de pinceau, une musique à sa façon de danser : au musée, écoute Mozart.'
  });
  de('j:jeu-rythmes', {
    'r:battement': 'Au carnaval, tout le monde avance ensemble : c’est le tambour qui garde le battement.'
  });
  de('j:jeu-solfege', {
    'r:rythme': 'Sur une partition, la forme de la note dit combien de temps elle dure : c’est ainsi qu’un rythme s’écrit.'
  });
  /* ---------- un film de tous les jours ---------- */
  de('v:bateau', {
    'j:jeu-films': 'Une boule de pâte coule, une coque de la même pâte flotte. Au petit cinéma, c’est toi qui changes sa forme.'
  });
  de('v:lune', {
    'j:jeu-films': 'La Lune est toujours à moitié éclairée. Au petit cinéma, fais-la tourner, et vois pourquoi un soir elle n’est qu’un croissant.'
  });
  de('v:arc', {
    'j:jeu-films': 'Pour voir un arc-en-ciel, on a la pluie devant soi et le Soleil dans le dos. Au petit cinéma, entre dans une goutte.'
  });
  de('v:boeuf', {
    'j:jeu-films': 'Retourne un A : tu vois deux cornes et un museau. Au petit cinéma, suis cette tête de bœuf jusqu’à ta lettre.'
  });
  de('v:hanzi', {
    'j:jeu-films': 'Un rond avec un point voulait dire Soleil. Au petit cinéma, regarde ce dessin devenir un caractère au pinceau.'
  });
  de('v:enclos', {
    'j:jeu-films': 'Avec une ficelle nouée, fais un carré, puis un rectangle tout fin : même tour, moins de place dedans. Le petit cinéma le montre.'
  });
  /* ---------- une idée et un jeu ---------- */
  de('s:trajet', {
    'j:jeu-3d-corps': 'La pomme passe par la bouche, l’estomac, puis l’intestin. En voyage dans le corps, tu suis le même tuyau.',
    'j:jeu-sante': 'Mâche bien : la pomme arrive dans ton ventre déjà écrasée, et ton estomac a moins de travail.'
  });
  de('s:passer', {
    'j:jeu-3d-corps': 'La paroi de l’intestin est très fine : les petits morceaux la traversent, et de l’autre côté, le sang les emporte.'
  });
  de('s:replis', {
    'j:jeu-3d-corps': 'Dans ton ventre, l’intestin est un long tuyau tout replié. En voyage dans le corps, regarde comme il se range bien.',
    'j:jeu-vivant': 'L’intestin, les poumons, les racines : là où beaucoup de choses doivent passer, le vivant fait des plis ou des branches.'
  });
  de('s:souffle', {
    'j:jeu-3d-corps': 'Pose la main sur ton ventre et respire : il se gonfle. En voyage dans le corps, tu trouves le muscle qui fait cela.',
    'j:jeu-sante': 'En colère, ou un peu peur ? Souffle doucement, ventre gonflé, puis dégonflé : le corps se calme peu à peu.'
  });
  de('s:airmuscle', {
    'j:jeu-3d-corps': 'L’oxygène monte à bord du sang dans les poumons, et descend au muscle, un peu comme on prend le métro.'
  });
  de('s:pouls', {
    'j:jeu-3d-corps': 'Tu sens ton cœur battre du dehors. En voyage dans le corps, tu le vois du dedans.',
    'j:jeu-sante': 'Pose deux doigts sur ton poignet, comme le docteur : compte quinze secondes, multiplie par quatre, et tu as ton pouls.'
  });
  de('s:pompes', {
    'j:jeu-3d-corps': 'Le cœur a deux côtés, séparés par un mur. Visite-les : l’un sert les poumons, l’autre tout le corps.',
    'j:jeu-microscope': 'De très près, le muscle du cœur montre des cellules accrochées les unes aux autres : elles se serrent toutes ensemble.'
  });
  de('s:debit', {
    'j:jeu-3d-corps': 'Au repos, tout ton sang fait un tour en une minute environ. Suis-le : poumons, cœur, corps, et retour.'
  });
  de('s:gardes', {
    'j:jeu-3d-corps': 'Dans le sang voyagent des globules rouges, qui portent l’oxygène, et des globules blancs, qui attrapent les microbes.',
    'j:jeu-vivant': 'Un genou écorché devient rouge et chaud, puis fait une croûte. Dessous, la peau se répare toute seule.'
  });
  de('s:vaccin', {
    'j:jeu-3d-corps': 'Après un vaccin, des cellules gardent le souvenir du microbe, parfois pendant des années. Elles voyagent dans tout le corps.',
    'j:jeu-sante': 'Ton carnet de santé garde la liste de tes vaccins : chacun a entraîné ton corps contre une maladie.'
  });
  de('s:arbreparente', {
    'j:jeu-3d-dinos': 'Un merle et un tyrannosaure marchent tous les deux sur trois doigts. Au musée, cherche d’autres airs de famille.',
    'j:jeu-vivant': 'Plus deux animaux ont de choses en commun dans leur corps, plus leurs branches sont proches dans l’arbre.'
  });
  de('s:gravitation', {
    'j:jeu-3d-fusee': 'Pour rester là-haut, il faut filer de côté très vite. Alors on tombe sans arrêt, et l’on manque toujours la Terre, comme la Lune.'
  });
  de('j:jeu-3d-ocean', {
    's:loutre': 'Dans la mer, tout se tient : les poissons se cachent dans des algues que les oursins mangent, et la loutre mange les oursins.'
  });
  de('s:ranger', {
    'j:jeu-3d-ocean': 'Baleine, requin, pieuvre : tous nagent, mais ils ne sont pas proches parents. Ranger par adresse ne suffit pas.',
    'j:jeu-3d-safari': 'Des poils, des plumes, des écailles : au safari, regarde la peau de chaque animal, elle dit beaucoup de sa famille.',
    'j:jeu-foret': 'L’écureuil et le pic habitent le même arbre. L’un a des poils, l’autre des plumes : voilà un meilleur indice que l’adresse.'
  });
  de('s:boites', {
    'j:jeu-3d-ocean': 'La baleine remonte respirer et allaite son petit : elle est dans la boîte des mammifères, le requin non.',
    'j:jeu-foret': 'Pour trouver le nom d’un animal, le détective pose des questions : a-t-il des os ? des poils ? Chaque oui ouvre une boîte.'
  });
  de('j:jeu-3d-safari', {
    's:quimange': 'Dans la savane, la gazelle mange l’herbe et le lion mange la gazelle. Comme au pré, tout commence par une plante.',
    's:pyramide': 'Au safari, on voit de grands troupeaux et peu de lions : il faut beaucoup de gazelles pour nourrir un chasseur.'
  });
  de('s:ordre', {
    'j:jeu-3d-sentier': 'Huit, cinq et deux à additionner : prends d’abord huit et deux, cela fait dix, et le saut est plus facile.',
    'j:jeu-calcul': 'Deux plus neuf ? Pense neuf plus deux, c’est plus rapide. En course, prends l’ordre qui t’arrange.'
  });
  de('j:jeu-aeroport', {
    's:vecteurs': 'Le moteur pousse l’avion devant, le vent le pousse de côté. Le pilote ajoute ces deux flèches pour viser la piste.',
    's:fleches': 'Quatre flèches sur un avion : son poids, l’air qui porte les ailes, le moteur qui pousse, et l’air qui freine.'
  });
  de('s:newton', {
    'j:jeu-aeroport': 'Pour s’envoler, un avion doit prendre de la vitesse. Plus il est lourd, plus il faut le pousser, fort ou longtemps.',
    'j:jeu-olympiades': 'Pour partir vite, un coureur pousse le sol vers l’arrière, et le sol le pousse vers l’avant.'
  });
  de('s:equilibre', {
    'j:jeu-algebre': 'Dans la balance mystère, tout ce que tu enlèves à gauche, enlève-le à droite : elle reste droite.',
    'j:jeu-calcul': 'Huit, c’est cinq plus combien ? Pour trouver le trou, garde la même valeur des deux côtés du signe égal.'
  });
  de('s:equation', {
    'j:jeu-algebre': '« Je pense à un nombre, je le triple, j’ajoute deux : quatorze ! » Une boîte mystère, c’est cette devinette.'
  });
  de('s:carrecoupe', {
    'j:jeu-algebre': 'Coupe un carré de treize en dix et trois : un grand carré, deux rectangles, un petit carré. Avec une lettre, c’est pareil.'
  });
  de('s:machine', {
    'j:jeu-algebre': 'Un distributeur donne toujours la même chose pour le même bouton. La machine du jeu fait pareil avec les nombres.'
  });
  de('s:systeme', {
    'j:jeu-algebre': 'Deux croissants et un pain, puis un croissant et un pain : avec deux tickets de caisse, on retrouve chaque prix.'
  });
  de('s:reunir', {
    'j:jeu-calcul': 'Quatre doigts d’une main, trois de l’autre : les voir ensemble sans recompter, et ton dragon prend de l’avance.'
  });
  de('s:echange', {
    'j:jeu-calcul': 'Huit plus cinq : donne deux au huit pour faire dix, il reste trois. Cette ruse du dix fait gagner du temps.',
    'j:jeu-programme': 'Quand tu poses une addition, la petite retenue écrite en haut est un paquet de dix qui change de colonne.'
  });
  de('s:relatifs', {
    'j:jeu-calcul': 'Trois degrés, et la nuit en enlève cinq : on passe sous zéro. En calcul aussi, on peut descendre plus bas que zéro.',
    'j:jeu-meteo': 'Moins cinq le matin, plus trois à midi : cela fait huit degrés de plus. Le thermomètre est une droite debout.'
  });
  de('s:distribuer', {
    'j:jeu-calcul': 'Sept fois douze de tête ? Sept fois dix, puis sept fois deux, et l’on ajoute : c’est une ruse de champion.',
    'j:jeu-tables': 'Tu as oublié six fois sept ? Fais cinq fois sept, puis ajoute encore sept : quarante-deux.'
  });
  de('s:signes', {
    'j:jeu-calcul': 'T’enlever une dette, c’est te rendre plus riche : pense à cela, et moins par moins devient plus facile à retenir.'
  });
  de('s:champelec', {
    'j:jeu-chimie': 'Dans un atome, le noyau attire les électrons sans les toucher. Au labo, tu en fabriques un, pièce par pièce.'
  });
  de('j:jeu-chimie', {
    's:fondre': 'Au labo, regarde les petites billes : dans la glace elles se tiennent, dans l’eau elles glissent, dans la vapeur elles filent.'
  });
  de('s:agitation', {
    'j:jeu-chimie': 'Allume le feu sous la boîte : les molécules filent plus vite. C’est cette agitation que dit un thermomètre.',
    'j:jeu-foire': 'Une bille cogne un clou, et va à droite ou à gauche au hasard. Les molécules de l’air se cognent aussi, sans arrêt.'
  });
  de('s:diffusion', {
    'j:jeu-chimie': 'Une goutte d’encre s’étale toute seule dans l’eau. La chaleur s’étale dans une cuillère en suivant le même calcul.',
    'j:jeu-son': 'En s’éteignant, une corde perd d’abord ses petites vagues serrées. La chaleur aussi efface d’abord les bosses les plus fines.'
  });
  de('s:entropie', {
    'j:jeu-chimie': 'Mélanger du sel et du sable prend une seconde. Au labo, essaie de les démêler : c’est bien plus long !',
    'j:jeu-hasard': 'Secoue une boîte de perles rouges et blanches : elles se mélangent. Le hasard a très peu de chances de les ranger.'
  });
  de('s:masse', {
    'j:jeu-chimie': 'Un noyau pèse un peu moins que ses morceaux séparés : la différence est partie en énergie quand ils se sont unis.',
    'j:jeu-planetes': 'Le Soleil perd un peu de sa masse en brillant. Il est si énorme qu’en des milliards d’années, cela se voit à peine.'
  });
  de('s:niveaux', {
    'j:jeu-chimie': 'Dans le grand tableau des atomes, on change de ligne quand les électrons commencent un nouvel étage.',
    'j:jeu-son': 'Une corde de guitare ne chante que les vagues qui tiennent entre ses deux bouts. L’électron, dans l’atome, a aussi les siennes.'
  });
  de('s:carburant', {
    'j:jeu-chimie': 'Du sucre et de l’oxygène entrent, de l’eau et un gaz sortent. Au labo, compte les atomes : aucun ne manque.',
    'j:jeu-vivant': 'Même en hiver, ton corps reste vers trente-sept degrés : il se chauffe avec l’énergie de tes repas.'
  });
  de('j:jeu-circuits', {
    's:lampe': 'Une guirlande simple, c’est une seule boucle : débranche un fil, et tout s’éteint. Suis le chemin du doigt.',
    's:courant': 'Sur une guirlande à une seule boucle, la première lampe ne prend rien aux autres : le même courant les traverse toutes.',
    's:chaine': 'Derrière une guirlande allumée, il y a peut-être un barrage, une éolienne ou une centrale, à des kilomètres de chez toi.'
  });
  de('s:conduire', {
    'j:jeu-circuits': 'La clé laisse passer le courant, la gomme non. Et la mine de crayon ? À l’atelier, tu peux l’essayer.'
  });
  de('s:eclat', {
    'j:jeu-circuits': 'Deux piles à la suite, et l’ampoule brille plus fort. Deux ampoules à la suite, et elles faiblissent. Essaie !'
  });
  de('s:serie', {
    'j:jeu-circuits': 'Sur une vieille guirlande, une lampe grillée éteignait tout. Si chacune a sa boucle, les autres restent allumées.'
  });
  de('s:ohm', {
    'j:jeu-circuits': 'Un fil très long et très fin freine le courant : la lampe brille moins. La loi d’Ohm permet de le prévoir.'
  });
  de('s:puissance', {
    'j:jeu-circuits': 'Une petite guirlande prend l’énergie tout doucement, un radiateur l’avale : c’est ce que compte la puissance.',
    'j:jeu-maison': 'À la maison, ce qui chauffe prend le plus : le four, la bouilloire, le radiateur. Une petite lampe prend bien moins.'
  });
  de('j:jeu-codes', {
    's:lettres': 'Dans un code secret, une lettre en cache une autre. En algèbre, une lettre cache un nombre.'
  });
  de('s:polariseurs', {
    'j:jeu-codes': 'Un espion qui mesure un grain de lumière risque de le changer, et de se trahir. Des messages secrets sont protégés ainsi.',
    'j:jeu-pomme': 'Certaines lunettes de soleil ont ce filtre. Penche la tête devant un écran : parfois, il devient tout noir.'
  });
  de('s:proteine', {
    'j:jeu-codes': 'La cellule lit un message en mots de trois lettres. À l’agence, tu cherches aussi la règle qui fait parler les lettres.',
    'j:jeu-vivant': 'Une lettre recopiée de travers, et la pièce fabriquée peut changer. Souvent, cela ne change rien du tout.'
  });
  de('s:couleurs', {
    'j:jeu-couleurs': 'Peinture rouge et peinture verte font un brun ; lumière rouge et lumière verte font du jaune. Compare au labo !',
    'j:jeu-lumiere': 'Au théâtre, un projecteur rouge et un vert sur le même mur font du jaune. Avec des lumières, essaie d’autres mélanges.'
  });
  de('j:jeu-cuisine', {
    's:proportion': 'La recette est pour quatre, et vous êtes huit : on double tout, la farine, les œufs et le lait.',
    's:passer': 'En cuisine, on coupe et l’on cuit. Ton ventre continue le travail, jusqu’à des morceaux trop petits pour l’œil.'
  });
  de('s:levier', {
    'j:jeu-engrenages': 'Un long bras de levier, une petite roue qui en fait tourner une grande : chaque fois, on gagne en force et l’on fait plus de tours.',
    'j:jeu-olympiades': 'Un long bras lance loin : quand l’épaule tourne un peu, la main, tout au bout, fait beaucoup de chemin.'
  });
  de('s:ressort', {
    'j:jeu-engrenages': 'Un jouet à remonter garde ton effort dans un ressort. Il le rend peu à peu à ses roues dentées, et le jouet avance.',
    'j:jeu-sports': 'Avant de sauter, tu plies les genoux. Les tendons de tes jambes s’étirent, puis rendent une part de l’effort, comme un ressort.'
  });
  de('j:jeu-ferme', {
    's:poussin': 'À la ferme, la poule couve environ vingt et un jours. Elle retourne souvent ses œufs, pour les chauffer partout.'
  });
  de('s:ressembler', {
    'j:jeu-ferme': 'Un poulain peut avoir la couleur de sa mère et la tache blanche de son père. À la ferme, cherche les airs de famille.',
    'j:jeu-vivant': 'Un frère et une sœur ont les mêmes parents, et pourtant ils sont différents : chacun a reçu un autre mélange.'
  });
  de('j:jeu-foire', {
    's:entropie': 'Mille billes lâchées sur la planche font presque toujours un tas au milieu : il y a bien plus de chemins pour y aller.'
  });
  de('s:grain', {
    'j:jeu-foire': 'On ne sait pas où ira une bille, mais on connaît la forme du tas. Pour des grains de lumière, on prévoit aussi le dessin entier.',
    'j:jeu-pomme': 'Un seul point ne dit rien. Attends-en beaucoup, et les bandes apparaissent peu à peu, comme un dessin en pointillés.'
  });
  de('s:saule', {
    'j:jeu-foret': 'Le bois d’un tronc énorme n’a presque pas vidé la terre : en forêt, les arbres se construisent surtout avec l’air et l’eau.'
  });
  de('s:deuxvies', {
    'j:jeu-foret': 'Sous une feuille, une chenille mange avant son grand changement. En forêt, observe-la sans la déranger.',
    'j:jeu-potager': 'La chenille mange les choux, le papillon boit les fleurs : au potager, c’est le même animal à deux âges de sa vie.'
  });
  de('s:quimange', {
    'j:jeu-foret': 'La chouette mange le mulot, le mulot mange des graines. En forêt, une plume ou une trace raconte un repas.'
  });
  de('s:feuillemorte', {
    'j:jeu-foret': 'Soulève les feuilles au pied d’un arbre : cloportes, vers, fils blancs de champignon. C’est toute une équipe de nettoyage !',
    'j:jeu-potager': 'Des épluchures et des feuilles mortes deviennent du compost : les petites bêtes les mangent, et nourrissent le potager.'
  });
  de('j:jeu-foret', {
    's:pyramide': 'En forêt, il y a des milliers de chenilles, beaucoup de mésanges, et très peu de rapaces : chacun a besoin de nombreux repas.'
  });
  de('j:jeu-fractions', {
    's:fractions': 'Un demi et un quart de pizza ? Recoupe la moitié en deux quarts, et compte : trois quarts.',
    's:rapports': 'La moitié d’un tiers de pizza, c’est un sixième. Pour les parts comme pour les notes, on multiplie les fractions.'
  });
  de('s:accord', {
    'j:jeu-fractions': 'Trois vagues d’une note pendant deux de l’autre : la musique aussi se compare en fractions, comme des parts de pizza.',
    'j:jeu-melodies': 'Chantez « Frère Jacques » en canon, chacun son tour : les notes tombent ensemble, et leurs vagues se retrouvent souvent.',
    'j:jeu-son': '« Ah ! vous dirai-je, maman » : entre « Ah vous » et « dirai », l’air saute d’une quinte. Au labo, vois ses vagues.'
  });
  de('s:ensemble', {
    'j:jeu-hasard': 'Quand presque tout le monde est protégé, la maladie a peu de chances de passer. Une chance, cela se compte.',
    'j:jeu-vivant': 'Un virus saute de l’un à l’autre. S’il ne rencontre presque que des gens protégés, il s’arrête.'
  });
  de('s:pois', {
    'j:jeu-hasard': 'Lance deux pièces : deux fois pile, c’est environ une fois sur quatre. Un pois ridé apparaît avec la même chance.',
    'j:jeu-vivant': 'Deux parents bruns peuvent avoir un enfant roux : ils portaient la version rousse sans le montrer, comme les pois ronds.'
  });
  de('s:groupe', {
    'j:jeu-horloge': 'Il est neuf heures. Dans cinq heures, il sera deux heures : sur le cadran, on recommence à compter après douze.'
  });
  de('s:lettres', {
    'j:jeu-logique': 'Dans une énigme, un dessin peut tenir la place d’un nombre à trouver. Une lettre fait exactement ce travail.'
  });
  de('s:scalaire', {
    'j:jeu-lumiere': 'Éclaire un mur bien en face, puis de biais : de biais, la même lumière s’étale, et chaque endroit en reçoit moins.'
  });
  de('j:jeu-lumiere', {
    's:maxwell': 'La lumière du phare et les ondes de la radio sont de la même famille : un seul calcul les décrit toutes.'
  });
  de('s:ombre', {
    'j:jeu-lumiere': 'Approche ta main de la lampe : son ombre devient géante sur le mur. Avec le phare, tu retrouves la même règle.'
  });
  de('s:noir', {
    'j:jeu-lumiere': 'La nuit, un marin voit le phare parce que sa lumière entre dans son œil. Si la lampe s’éteint, il ne voit plus rien.'
  });
  de('s:miroir', {
    'j:jeu-lumiere': 'Tourne un peu le miroir, et le rayon part ailleurs : il repart toujours aussi penché qu’il est arrivé.'
  });
  de('s:refraction', {
    'j:jeu-lumiere': 'Une piscine paraît moins profonde qu’elle ne l’est : en sortant de l’eau, la lumière change de direction.'
  });
  de('s:fondre', {
    'j:jeu-matiere': 'Un glaçon, une flaque, de la buée sur la vitre : c’est toujours de l’eau. Au labo, fais-la changer de forme.'
  });
  de('j:jeu-matiere', {
    's:pull': 'Au labo, on emballe pour garder le chaud, et aussi pour garder le froid : une glacière et un pull font le même métier.'
  });
  de('s:froid', {
    'j:jeu-matiere': 'Une boisson fraîche se réchauffe sur la table : la chaleur de la pièce y entre, jusqu’à ce que tout soit pareil.',
    'j:jeu-terre': 'La Terre reçoit de la chaleur du Soleil, et en renvoie vers l’espace. Sa température vient de cet échange.'
  });
  de('s:capacite', {
    'j:jeu-matiere': 'Vide, une casserole sur le feu brûle vite. Pleine d’eau, elle met longtemps : l’eau avale beaucoup de chaleur.',
    'j:jeu-terre': 'Près de la mer, les hivers sont plus doux : l’eau a gardé la chaleur de l’été, et la rend tout doucement.'
  });
  de('s:fonctions', {
    'j:jeu-melodies': 'Quand deux flûtes jouent ensemble, l’air ne fait qu’un seul mouvement : la somme de leurs deux courbes.'
  });
  de('s:trembler', {
    'j:jeu-melodies': 'Pose les doigts sur ta gorge et chante un air : tu sens ta mélodie trembler.'
  });
  de('s:aigu', {
    'j:jeu-melodies': 'Une voix d’enfant est plus aiguë qu’une voix d’adulte : ses cordes vocales sont plus courtes, et tremblent plus vite.'
  });
  de('s:fort', {
    'j:jeu-melodies': 'Chante un air tout bas, puis très fort : la mélodie est la même, ce sont les vagues qui ont grandi.'
  });
  de('s:hertz', {
    'j:jeu-melodies': 'Le la qui sert à s’accorder fait quatre cent quarante vagues par seconde : bien trop vite pour les compter à l’œil.',
    'j:jeu-son': 'Un sifflet pour chien fait plus de vingt mille vagues par seconde. Le chien l’entend, toi non.'
  });
  de('s:voyage', {
    'j:jeu-melodies': 'Loin de la scène, tu vois frapper le tambour, puis tu l’entends : la musique met du temps à venir jusqu’à toi.'
  });
  de('s:demitons', {
    'j:jeu-melodies': 'Commence « Frère Jacques » plus haut ou plus bas : on le reconnaît, car les pas entre les notes sont restés pareils.',
    'j:jeu-son': 'Sur une guitare, les cases se serrent de plus en plus en approchant de la caisse. L’oreille, elle, entend toujours le même pas.'
  });
  de('s:superposer', {
    'j:jeu-melodies': 'Deux notes presque pareilles, jouées ensemble, font « ouah, ouah » : leurs vagues s’aident, puis se contrarient.'
  });
  de('s:fourier', {
    'j:jeu-melodies': 'Un violon et une flûte jouent la même note, et tu les reconnais : chacun y mêle d’autres petites vagues, à sa façon.',
    'j:jeu-son': 'Dans une seule note de cloche se cachent plusieurs sons. Au labo, tu peux les chercher un par un.'
  });
  de('s:echantillon', {
    'j:jeu-melodies': 'Une chanson dans un ordinateur est une longue liste de nombres : souvent plus de quarante mille pour une seule seconde.'
  });
  de('s:decimaux', {
    'j:jeu-mesures': 'Un mètre et trois dixièmes, c’est un mètre et trente centimètres. Pour écrire ta taille, tu as besoin des dixièmes.',
    'j:jeu-monnaie': 'Cinquante centimes, ce sont cinq dixièmes d’euro : ton porte-monnaie compte déjà avec des dixièmes.'
  });
  de('s:aire', {
    'j:jeu-mesures': 'Un carré d’un demi-mètre de côté ne couvre qu’un quart de mètre carré. Dessine-le par terre, et vérifie.'
  });
  de('s:tiede', {
    'j:jeu-meteo': 'Le thermomètre du bain et celui du dehors disent la même chose : plus chaud, plus froid, ou entre les deux.'
  });
  de('s:pull', {
    'j:jeu-meteo': 'On annonce zéro degré, et tu mets ton pull. Il ne chauffe pas l’hiver : il garde la chaleur que ton corps fabrique.'
  });
  de('s:montagne', {
    'j:jeu-meteo': 'En montagne, l’air est moins serré. Un paquet de chips fermé en bas s’y gonfle comme un petit ballon !'
  });
  de('s:lentille', {
    'j:jeu-microscope': 'Une lentille fait une grande image de la peau d’oignon, une autre la grandit encore : voilà un microscope.'
  });
  de('s:oignon', {
    'j:jeu-microscope': 'La peau d’oignon est si fine que la lumière la traverse. Sous le microscope, elle a l’air d’un mur de briques.',
    'j:jeu-vivant': 'Un oignon est fait de cellules, un caillou non : c’est un bon indice pour savoir ce qui est vivant.'
  });
  de('s:troiscellules', {
    'j:jeu-microscope': 'Au microscope, la feuille se reconnaît à ses grains verts, et la bactérie à sa taille minuscule.',
    'j:jeu-vivant': 'Un virus n’a pas de cellule à lui : il se sert de celles des autres. Est-il vivant ? Même les savants en discutent.'
  });
  de('s:mains', {
    'j:jeu-microscope': 'Des mains qui ont l’air propres ne le sont pas pour un microscope. C’est pour cela qu’on les lave avant de manger.',
    'j:jeu-sante': 'Du savon, de l’eau, et on frotte aussi entre les doigts : voilà un des meilleurs gestes contre les microbes.'
  });
  de('s:proportion', {
    'j:jeu-monnaie': 'Un kilo de pommes coûte deux euros, trois kilos en coûtent six. Avec une promotion, attention, la règle change !'
  });
  de('s:solide', {
    'j:jeu-olympiades': 'Une patineuse qui tourne serre les bras contre elle, et accélère : l’endroit où est le poids change tout.'
  });
  de('s:fractions', {
    'j:jeu-patisserie': 'Un demi-litre de lait et un quart de litre : pour savoir combien verser, on recompte tout en quarts.'
  });
  de('s:partager', {
    'j:jeu-patisserie': 'Douze sablés pour quatre amis : on les donne un par un, et chacun en reçoit trois.'
  });
  de('s:matrices', {
    'j:jeu-pixel': 'Une image de carreaux est un tableau de cases. Pose deux tableaux l’un sur l’autre, et tu mélanges deux dessins.'
  });
  de('s:etirer', {
    'j:jeu-pixel': 'Agrandis deux fois un dessin fait de carreaux : chaque trait est deux fois plus long, et garde sa direction.'
  });
  de('s:poids', {
    'j:jeu-planetes': 'Sur la Lune, tu sauterais bien plus haut : tu as la même masse, mais tu y pèses environ six fois moins.'
  });
  de('s:generale', {
    'j:jeu-planetes': 'La planète Mercure ne suivait pas tout à fait les calculs de Newton. Ceux d’Einstein sont tombés juste.'
  });
  de('s:retard', {
    'j:jeu-planetes': 'Quand tu regardes une étoile, sa lumière est partie il y a des années : regarder loin, c’est regarder avant.'
  });
  de('s:franges', {
    'j:jeu-pomme': 'Derrière deux portes, les vagues se croisent, et par endroits l’eau reste calme. La lumière a aussi ses coins tranquilles.'
  });
  de('j:jeu-pomme', {
    's:photon': 'Au labo de la pomme, la lumière frappe l’écran un point à la fois, comme les premières gouttes de pluie sur le sol.'
  });
  de('s:elan', {
    'j:jeu-pomme': 'Sur une balançoire, sans pousser, tu ne remontes jamais plus haut que ton départ. La bille non plus.',
    'j:jeu-sports': 'Pour sauter loin, on prend de l’élan : la vitesse gagnée en courant sert au moment du saut.'
  });
  de('s:perdue', {
    'j:jeu-pomme': 'La pomme lâchée s’arrête par terre. Son énergie a chauffé un tout petit peu le sol, l’air et la pomme.',
    'j:jeu-terre': 'Le Soleil chauffe le sol, et le sol renvoie sa chaleur : au labo de la Terre, on peut faire les comptes, rien ne manque.'
  });
  de('s:travail', {
    'j:jeu-pomme': 'Une bille descend une rampe douce ou une rampe raide de même hauteur : si rien ne freine, elle arrive en bas à la même vitesse.'
  });
  de('s:deuxportes', {
    'j:jeu-pomme': 'Jette deux cailloux dans une mare : leurs ronds se croisent et se traversent. Deux billes, elles, se cogneraient.'
  });
  de('s:horloge', {
    'j:jeu-pomme': 'Dans un satellite, une horloge ne bat pas tout à fait comme la tienne. Il faut la corriger, sinon le plan du téléphone se trompe.'
  });
  de('s:simultane', {
    'j:jeu-pomme': 'Deux pétards éclatent ensemble pour toi. Pour quelqu’un qui file presque aussi vite que la lumière, l’un peut éclater avant l’autre.'
  });
  de('s:incertitude', {
    'j:jeu-pomme': 'Sur une photo nette, on voit où est la balle ; sur une photo floue, on voit où elle va. Ce n’est qu’une image, mais elle aide.',
    'j:jeu-son': 'Une note très courte fait juste « toc » : impossible de dire si c’est un do ou un ré. L’électron a un flou semblable.'
  });
  de('s:paniers', {
    'j:jeu-potager': 'Trois rangs de six salades, ou six rangs de trois : la récolte est la même, mais pas la forme du jardin.',
    'j:jeu-tables': 'Trois sorciers avec six grenouilles chacun, ou six sorciers avec trois : autant de grenouilles, mais pas la même histoire !'
  });
  de('j:jeu-potager', {
    's:tourner': 'Regarde le potager depuis l’autre bord : les rangées sont devenues des colonnes, et le nombre de salades n’a pas bougé.',
    's:saule': 'Une courge énorme ne laisse pas de trou dans le potager : elle est faite surtout d’eau, et d’une part prise à l’air.'
  });
  de('s:graine', {
    'j:jeu-potager': 'Avant de semer des haricots, on peut les laisser tremper une nuit : l’eau commence à les réveiller.'
  });
  de('s:feuille', {
    'j:jeu-potager': 'Oubliée dans le noir, une salade jaunit : ses feuilles ont besoin de lumière pour fabriquer leur sucre.',
    'j:jeu-vivant': 'Une cellule verte a besoin de lumière, d’eau et d’air. Au labo, enlève-lui la lumière : elle ne peut plus se nourrir seule.'
  });
  de('s:bilanplante', {
    'j:jeu-potager': 'La nuit, les plantes du potager ne fabriquent plus de sucre. Elles se servent de celui du jour, et respirent.',
    'j:jeu-terre': 'Au printemps, les plantes prennent beaucoup de gaz carbonique dans l’air ; en hiver, elles en rendent. La Terre semble respirer.'
  });
  de('s:fleurfruit', {
    'j:jeu-potager': 'La fleur de courgette fane, et derrière elle une courgette grossit : au potager, une abeille est passée par là.'
  });
  de('s:vecteurs', {
    'j:jeu-robot': 'Trois pas à droite, puis deux vers le haut, ou l’inverse : s’il n’y a pas de mur, le robot arrive au même endroit.'
  });
  de('s:composer', {
    'j:jeu-robot': 'Avance puis tourne, ou tourne puis avance : le robot n’arrive pas à la même place. Ici, l’ordre compte.'
  });
  de('s:rapports', {
    'j:jeu-son': 'Monte d’une quinte, puis d’une quarte : au labo, tu tombes juste sur l’octave, avec le même nom de note.'
  });
  de('s:octaves', {
    'j:jeu-son': 'Une roue tourne et claque contre une carte : elle chante. Deux fois plus vite, et la note monte d’une octave.'
  });
  de('s:comma', {
    'j:jeu-son': 'Douze quintes bien justes, et l’on ne retombe pas tout à fait sur le do. Au labo, tu entends ce « presque do ».'
  });
  de('s:douzieme', {
    'j:jeu-son': 'D’un do au suivant, compte les touches du piano, blanches et noires : douze pas, tous pareils pour l’oreille.',
    'j:partitions': 'Grâce aux douze pas égaux, on peut jouer un air en partant de n’importe quelle touche du piano : il reste reconnaissable.'
  });
  de('j:jeu-sports', {
    's:airmuscle': 'Après la course, tu souffles encore longtemps : tes muscles ont encore besoin d’oxygène, et le sang leur en apporte.'
  });
  de('s:anneau', {
    'j:jeu-tables': 'Sept fois huit, c’est sept fois cinq plus sept fois trois. En apprenant tes tables, tu te sers déjà de cette grande règle.'
  });
  de('s:paquets', {
    'j:jeu-tables': 'Une voiture a quatre roues, trois voitures en ont douze. Cherche des paquets pareils autour de toi : ce sont tes tables.'
  });
  de('s:tourner', {
    'j:jeu-tables': 'Si tu sais trois fois huit, tu sais huit fois trois : tourne le rectangle, et la moitié des tables est déjà apprise.'
  });
  de('s:chaine', {
    'j:jeu-terre': 'Une goutte s’envole grâce au Soleil, retombe en pluie sur la montagne, descend, et peut faire tourner un barrage.'
  });
  de('s:carnot', {
    'j:jeu-terre': 'Une centrale rejette toujours de la chaleur, dans l’air ou dans une rivière. Le nuage des grandes tours, c’est de l’eau.'
  });
  de('s:milliards', {
    'j:jeu-vivant': 'Une cellule devient deux, puis quatre, puis huit : c’est comme cela que tu grandis, et que ta peau se répare.'
  });
  de('s:geante', {
    'j:jeu-vivant': 'Dans une très grosse cellule, l’oxygène mettrait trop longtemps à atteindre le centre. Au labo, essaie de la nourrir.'
  });
  de('s:utero', {
    'j:jeu-vivant': 'Au départ, une seule cellule ; à la naissance, des milliards : de la peau, du cœur, des os, chacune avec son travail.'
  });
  de('s:loutre', {
    'j:jeu-vivant': 'Quand un animal s’en va, tout son milieu change. Sans loutres, des algues et des poissons disparaissent aussi.'
  });
  de('s:lynxlievre', {
    'j:jeu-vivant': 'Les vieux carnets des marchands de fourrures du Canada le montrent : il y a beaucoup de lynx, puis très peu, et cela recommence.'
  });
  de('s:adn', {
    'j:jeu-vivant': 'Compare deux plans lettre à lettre : plus ils se ressemblent, plus les deux êtres vivants sont proches parents.'
  });
  de('s:becs', {
    'j:jeu-vivant': 'Pour casser une noix, il faut le bon outil. Quand le milieu change, ce ne sont plus les mêmes becs qui trouvent à manger.'
  });
  de('j:jeu-vivant', {
    's:generations': 'Au labo, l’oiseau, c’est toi : tu attrapes ceux que tu vois le mieux, et sans le vouloir, tu tries la population.'
  });
  de('s:cousins', {
    'j:jeu-vivant': 'Deux cousins ont les mêmes grands-parents. Nous et les chimpanzés avons aussi des ancêtres communs, mais bien plus anciens.'
  });
  de('s:derivegenes', {
    'j:jeu-vivant': 'Tire quelques billes au hasard dans un sac, remplis-le avec les mêmes couleurs, recommence : une couleur finit par disparaître.'
  });
  de('o:vague', {
    'j:jeu-grandes-oeuvres': 'Une montagne se cache sous l’écume, minuscule. Entre dans la vague, et retrouve-la à la loupe.'
  });
  de('o:rue', {
    'j:jeu-grandes-oeuvres': 'Tous les toits filent vers un seul point caché. Entre dans cette rue mouillée, et trouve-le du doigt.'
  });
  de('o:bain', {
    'j:jeu-grandes-oeuvres': 'On regarde d’en haut, comme si on était debout à côté. Entre, bouge le cadre, et vois ce qui se perd.'
  });
  de('o:coq', {
    'j:jeu-grandes-oeuvres': 'Une lanterne en bas, et une autre lumière que l’on ne voit pas. Entre, et éteins-les l’une après l’autre.'
  });
  de('o:nuit', {
    'j:jeu-grandes-oeuvres': 'Enlève le jaune, puis le bleu, et regarde ce qui reste du ciel. Entre dans la nuit de Van Gogh.'
  });
  de('o:danse', {
    'j:jeu-grandes-oeuvres': 'Une jambe en l’air, un cercle de feu, et rien ne tombe. Entre, fais le tour, et cherche où va le poids.'
  });
  de('o:poteau', {
    'j:jeu-grandes-oeuvres': 'Une reine porte un roi sans plier. Entre au palais d’Ikere, tourne autour, et cherche qui est le plus grand.'
  });
  de('o:proue', {
    'j:jeu-grandes-oeuvres': 'Un visage regardait la mer, à l’avant d’une pirogue. Entre avec respect, et suis ses spirales du doigt.'
  });
  de('o:tunique', {
    'j:jeu-grandes-oeuvres': 'Des carrés se suivent, et soudain l’un manque. Entre dans ce tissage du Pérou, et retrouve le rythme.'
  });
  de('o:fete', {
    'j:jeu-grandes-oeuvres': 'Des centaines de gens passent le pont, et un bateau est de travers. Entre dans la foule, et choisis ton cadre.'
  });
  de('o:gard', {
    'j:jeu-grandes-oeuvres': 'Monte une arche pierre par pierre, puis enlève le bois. Entre sous le pont du Gard, et regarde-la tenir.'
  });
  de('o:rakhsh', {
    'j:jeu-grandes-oeuvres': 'Une corde bien droite, un cheval qui bondit. Entre dans le pré, déplace Rakhsh, et regarde la corde retomber.'
  });
  de('o:bouquetin', {
    'j:jeu-grandes-oeuvres': 'Six grosses pierres, et l’on ne voit rien. Entre, ajoutes-en, puis recule : un bouquetin sort du sol.'
  });
  de('o:antilope', {
    'j:jeu-grandes-oeuvres': 'De la poudre d’or dans un plateau, une petite antilope dans l’autre. Entre, et trouve le poids juste.'
  });
  de('o:couverture', {
    'j:jeu-grandes-oeuvres': 'Un losange coupé en deux, une moitié à chaque bord. Entre, pose la couverture sur des épaules, et recolle-le.'
  });
  /* ---------- les fractions, la mesure, les figures, le hasard, les suites (K2) ---------- */
  de('s:pareilles', {
    's:partdepart': 'Plier la feuille coupait chaque part en deux. Couper la tablette dans l’autre sens fait pareil : des cases plus petites, et plus nombreuses.',
    's:fractions': 'Un demi, c’est deux quarts. Pour ajouter un demi et un quart, on change le nom du demi, et tout se compte en quarts.',
    's:entredeux': 'Un demi et deux quarts ont deux noms, mais un seul endroit sur la règle : la puce tombe exactement sur le même point.',
    's:sansfin': 'Une moitié, c’est deux quarts. On peut donc toujours couper en deux ce qui reste, et la feuille n’est jamais tout à fait finie.',
    'j:jeu-programme': 'Un demi, deux quarts : la même part a plusieurs noms, et le cahier de l’école en fait une ligne du CE2.',
    'j:jeu-fractions': 'Il ne reste que des huitièmes de pizza, et l’on te demande une moitié. Combien de parts mets-tu dans la boîte ?'
  });
  de('s:toupie', {
    's:groupe': 'Tourner l’étoile de mer d’un cran, puis de deux : cela fait trois crans. Des gestes qui s’enchaînent et se défont, voilà un groupe.',
    's:coins': 'Un angle dit de combien on a tourné. Mets bout à bout les trois coins d’un triangle : tu as tourné d’un demi-tour.',
    'j:jeu-flocons': 'Un flocon se retrouve six fois en un tour. À la fabrique, plie, découpe, déplie, puis fais tourner le tien et compte les clics.',
    'j:jeu-formes': 'Un carré, un triangle : fais-les tourner à l’atelier. L’un se retrouve en un quart de tour, l’autre pas encore.'
  });
  de('s:coins', {
    's:paver': 'Les coins d’un triangle font un demi-tour. Deux triangles en font donc un entier, et l’on peut couvrir tout le sol.',
    's:generale': 'Sur une feuille, les coins d’un triangle font un demi-tour. Sur un ballon, ils font plus : c’est le signe d’un monde courbé.',
    's:pythagore': 'Parmi tous les triangles, certains ont un coin bien droit, comme celui d’une feuille. C’est à eux que la règle de Pythagore s’applique.',
    'j:jeu-formes': 'Pour paver sans trou, les coins doivent s’emboîter. Trois coins d’un triangle font une ligne bien droite : quelle chance !',
    'j:jeu-3d-globe': 'Sur le globe, va du pôle à l’équateur, longe-le, puis remonte : ton triangle a trois coins trop grands pour une feuille.'
  });
  de('s:millefois', {
    's:entropie': 'Mille dés lancés se rangent presque également. Des milliards de grains agités se mélangent aussi, et ne se trient plus jamais seuls.',
    's:memoire': 'Sur mille lancers, tout s’équilibre à peu près. Ce n’est pas que la pièce se rattrape : elle ne sait même pas ce qui est sorti.',
    's:deuxdes': 'Avec un dé, chaque face sort autant. Avec deux dés que l’on ajoute, le sept revient bien plus souvent que les autres.',
    'j:jeu-foire': 'Une machine lance le dé mille fois pour toi : les colonnes sautent, puis se calment, presque à la même hauteur.',
    'j:jeu-hasard': 'Une partie se gagne parfois par chance. Joue beaucoup de parties à la fête foraine, et c’est la meilleure idée qui l’emporte.'
  });
  de('s:partager', {
    's:moyenne': 'Mettre tous les bonbons en commun, puis en donner autant à chacun : ce que chacun reçoit, c’est la moyenne.',
    's:moitie': 'Partager pareil entre deux enfants, c’est donner une fraise à chacun. S’il n’y a qu’une brioche, on la coupe en deux moitiés.'
  });
  de('s:moitie', {
    's:pluspetit': 'Une brioche pour deux : chacun en a la moitié. Si un ami arrive, il faut recouper, et toutes les parts rétrécissent.',
    's:pliage': 'Pour savoir si deux moitiés sont pareilles, on plie. Et si les bords se recouvrent parfaitement, le pli est un axe de symétrie.',
    'j:jeu-fractions': 'À la pizzeria, un client veut une moitié : coupe, puis vérifie que les deux parts sont vraiment pareilles.',
    'j:jeu-programme': '« Une moitié, c’est une part sur deux parts égales » : dans le cahier de l’école, une ligne du CP en parle.'
  });
  de('s:pluspetit', {
    's:pareilles': 'Couper plus fin donne des parts plus petites, mais plus nombreuses : deux petits quarts font juste une moitié.',
    's:disque': 'Plus on coupe la tarte, plus les parts sont fines. Très fines, elles deviennent presque droites, et le disque se range en rectangle.',
    'j:jeu-fractions': 'Quatre clients ou huit pour la même pizza ? Au comptoir, tu vois tout de suite qui aura la plus petite part.',
    'j:jeu-patisserie': 'Une tarte à partager attend sur le comptoir : plus il y a d’amis, plus on coupe, et plus la part de chacun est petite.'
  });
  de('s:echange', {
    's:entredeux': 'Dix unités valent une dizaine. De même, quatre sauts d’un quart valent un entier, et la puce peut continuer après.'
  });
  de('s:reunir', {
    's:boutabout': 'Réunir des billes, c’est les compter ensemble. Mesurer un serpent, c’est réunir des pas pareils, bout à bout, et les compter.'
  });
  de('s:boutabout', {
    's:carreaux': 'Pour une longueur, on aligne des pieds. Pour une surface, on pose des carreaux : il faut toujours choisir avec quoi l’on compte.',
    'j:jeu-mesures': 'Après les pieds de souris et d’ours, prends une vraie règle : à l’atelier, tout le monde mesure avec la même unité.',
    'j:jeu-programme': 'Choisir une unité, la poser bout à bout, compter : c’est une ligne du cahier de l’école, au CP.'
  });
  de('s:tourner', {
    's:partdepart': 'Trois colonnes et deux rangées font six cases, comme un potager. Une case sur six : voilà la moitié d’un tiers.',
    's:carreaux': 'Le potager tourné garde ses choux, trois rangs de quatre ou quatre de trois. Douze carreaux peuvent aussi s’étirer en long.',
    's:deuxdes': 'Six rangs de six cases, comme un potager bien carré : on y range toutes les façons de lancer un dé rouge et un dé bleu.'
  });
  de('s:carreaux', {
    's:agrandir': 'Un carreau deux fois plus large et deux fois plus haut en couvre quatre petits. Avec des cubes, c’est encore plus fort.',
    's:pencher': 'Compter les carreaux marche pour un rectangle. Si la figure penche, on la redresse d’abord, sans rien ajouter ni enlever.',
    's:pythagore': 'Une aire se compte en carreaux. Compte ceux des deux petits carrés de Pythagore : ils remplissent juste le grand.',
    'j:jeu-mesures': 'Le tour d’une planche, ou la surface à peindre ? À l’atelier de Bricole, ce sont deux mesures, et deux outils.',
    'j:jeu-formes': 'Avec les mêmes pièces, on fait une forme trapue ou toute maigre. La place prise reste la même, pas le tour.',
    'j:jeu-films': 'Dans un film, deux enclos ont la même clôture, et pourtant l’un a plus d’herbe. Le tour et la surface sont deux choses.'
  });
  de('s:aire', {
    's:pencher': 'L’aire d’un rectangle, c’est sa longueur fois sa largeur. Une pile de cartes qui penche garde la même, car ce sont les mêmes cartes.'
  });
  de('s:pencher', {
    's:disque': 'Les tranches d’une pile glissent sans changer l’aire. Les parts d’une pizza se rangent aussi autrement, et l’on n’en perd pas une miette.',
    'j:jeu-formes': 'Un triangle est la moitié d’un parallélogramme. À l’atelier des formes, colle deux triangles pareils, et regarde.',
    'j:jeu-algebre': 'La balance mystère coupe et range des rectangles sans perdre un carreau, comme une pile de cartes que l’on pousse.'
  });
  de('s:disque', {
    's:tranches': 'Pour le disque, on coupe des parts de plus en plus fines. Sous une courbe, on fait pareil avec des rectangles tout minces.',
    'j:jeu-fractions': 'Une pizza en huit parts, rangées tête-bêche : à la pizzeria, on coupe ; ici, on les déroule pour mesurer le disque.',
    'j:jeu-formes': 'Un cercle, un rectangle : on croit que ce sont des formes étrangères. En coupant fin, l’une devient presque l’autre.'
  });
  de('s:sansfin', {
    's:pente': 'On s’approche de un sans jamais s’arrêter. Rapproche deux points d’une courbe de la même façon, et leur pente s’approche aussi d’un nombre.',
    's:tranches': 'Une infinité de morceaux peut remplir un carré, sans déborder. C’est ce qui permet d’ajouter des tranches de plus en plus fines.',
    'j:jeu-logique': 'Une image qui se contient elle-même, cela ressemble à une énigme du jardin. Pourtant, le compte tombe juste.',
    'j:jeu-3d-sentier': 'Fais la moitié du sentier, puis la moitié du reste, puis encore la moitié : arrives-tu un jour ? Tes jambes savent que oui.'
  });
  de('s:fonctions', {
    's:pente': 'Une fonction dit à quelle hauteur on est. Sa pente dit si l’on monte ou si l’on descend, et à quel point.',
    's:tranches': 'Une courbe donne une hauteur à chaque endroit. En additionnant toutes ces hauteurs, tranche par tranche, on trouve la surface dessous.'
  });
  de('s:pliage', {
    's:toupie': 'Le papillon se retrouve quand on le plie, l’étoile de mer quand on la tourne. Voilà deux façons de rester pareil.',
    'j:jeu-pixel': 'Dans une mosaïque, peins un côté, puis cherche la case jumelle de l’autre côté du pli : l’image devient un papillon.',
    'j:jeu-flocons': 'Plie, coupe, déplie : un seul coup de ciseaux se retrouve de chaque côté des plis, et le flocon apparaît.',
    'j:jeu-programme': 'Compléter une figure de l’autre côté d’un pli, sur un quadrillage : c’est une ligne du cahier de l’école, au CE2.'
  });
  de('s:carrecoupe', {
    's:pythagore': 'Un grand carré coupé en quatre, ou rempli de quatre triangles : la surface est la même, et deux façons de compter donnent une règle.'
  });
  de('s:sac', {
    's:moyenne': 'Tire une bille, remets-la, recommence, et compte les rouges. Chaque série donne un nombre ; leur moyenne, elle, bouge très peu.',
    's:millefois': 'Une bille tirée du sac, on ne peut pas la deviner. Mais si l’on recommence mille fois, on devine très bien combien il y en aura.',
    'j:jeu-hasard': 'À la fête foraine, regarde dans le sac avant de parier : la couleur la plus nombreuse a le plus de chances.',
    'j:jeu-foire': 'À la foire, une roue tourne sous un drap. On ne voit pas ses couleurs, mais chaque tirage aide à deviner, comme pour un sac fermé.'
  });
  de('s:encoreun', {
    's:paires': 'Après chaque nombre, il y en a encore un. C’est pour cela que chacun trouve toujours son double, même très loin.',
    'j:jeu-calcul': 'À la course, chaque bonne réponse fait avancer d’un pas. Pour les nombres aussi, un pas de plus est toujours possible.'
  });
  de('s:paires', {
    's:hotel': 'Chaque nombre a son double, et personne ne reste seul. À l’hôtel, chaque voyageur va dans cette chambre double.',
    'j:jeu-tables': 'Trouver le double, c’est réciter la table de deux. Ici, elle ne s’arrête pas à vingt : elle continue sans fin.'
  });
  de('s:hotel', {
    's:liste': 'À l’hôtel sans dernière chambre, un car sans fin trouve encore de la place. Les colliers sans fin, eux, sont trop nombreux.',
    's:sansfin': 'L’hôtel a une infinité de chambres. Le carré a une infinité de morceaux, et pourtant il tient sur une feuille.',
    'j:jeu-logique': 'Une seule règle, et tout le monde a sa chambre : comme dans une énigme, il faut trouver l’idée avant de bouger.',
    'j:jeu-enquetes': 'Une file de dominos sans fin, un hôtel sans fin : on ne vérifie pas tout, on trouve une règle qui marche pour chacun.'
  });
  de('s:liste', {
    'j:jeu-codes': 'Avec deux signes, on écrit tous les messages. Mais les messages sans fin ne tiennent dans aucune liste, même codée.'
  });
  de('s:collier', {
    's:encoreun': 'Et après la perle bleue ? On le sait grâce à la règle. Et après un nombre ? Encore un nombre, toujours !',
    's:impairs': 'Le collier répète toujours le même morceau. Les coins du carré, eux, grandissent, mais ils suivent une règle aussi.',
    'j:jeu-rythmes': 'Fort, doux, doux, fort, doux, doux : un rythme est un collier de sons, avec un morceau qui revient.',
    'j:jeu-programme': 'Trouver ce qui se répète, dire la règle, continuer : c’est une ligne du cahier de l’école, en grande section.'
  });
  de('s:paquets', {
    's:impairs': 'Quatre paquets de quatre font un beau carré. On peut aussi le bâtir coin après coin : un, trois, cinq, puis sept.'
  });
  de('s:paquets', {
    's:paires': 'Un double, c’est deux paquets pareils : deux fois cinq, dix. Chaque nombre peut faire deux paquets, même le plus géant.'
  });
  de('s:impairs', {
    's:doubler': 'D’un coin du carré au suivant, on ajoute toujours deux. Sur l’échiquier, on double, et là, plus rien n’arrête la montagne de grains.',
    'j:jeu-logique': 'Au jardin des énigmes, une suite cache sa règle. Ici, la règle se voit : chaque coin a deux carreaux de plus.',
    'j:jeu-pixel': 'Une mosaïque se construit case par case. Essaie coin par coin : le carré grandit, et il reste toujours carré.'
  });
  de('s:proportion', {
    's:agrandir': 'Deux fois plus de pain coûte deux fois plus. Mais un cube deux fois plus long ne pèse pas deux fois plus : il pèse huit fois plus !',
    's:doubler': 'Deux fois plus de pain, deux fois plus d’euros : cela monte tout droit. Doubler à chaque case, c’est une tout autre courbe.',
    's:vase': 'Dans un vase bien droit, deux fois plus d’eau monte deux fois plus haut. S’il a un gros ventre, ce n’est plus vrai.'
  });
  de('s:machine', {
    's:vase': 'La machine avale un nombre et en rend un autre. Le vase aussi : on verse de l’eau, et il répond par une hauteur.'
  });
  de('s:doubler', {
    's:sansfin': 'Doubler mène très vite à des nombres géants. Prendre la moitié, encore et encore, mène tout aussi vite à presque rien.',
    'j:jeu-echecs': 'Soixante-quatre cases, et une vieille légende : le sage qui offrit ce jeu au roi demanda des grains de blé.',
    'j:jeu-vivant': 'Au labo, une bactérie se coupe en deux, puis en quatre, puis en huit. L’échiquier de blé grandit de la même façon.'
  });
  de('s:entredeux', {
    'j:jeu-fractions': 'Cinq quarts de pizza, c’est une pizza entière et encore une part : une commande peut dépasser un.',
    'j:jeu-mesures': 'Entre deux grands traits de la règle, il y en a de petits : mesurer, c’est souvent tomber entre deux nombres.'
  });
  de('s:tranches', {
    'j:jeu-gazette': 'Dans un graphique de journal, des barres côte à côte s’additionnent. Rends-les très fines, et tu mesures sous une courbe.'
  });
  de('s:pythagore', {
    'j:jeu-formes': 'Quatre triangles pareils et un grand carré : une preuve peut être un casse-tête dont les pièces glissent.',
    'j:jeu-algebre': 'Un carré se découpe en morceaux à la balance mystère. Pythagore joue au même jeu, avec quatre triangles et un trou.'
  });
  de('s:memoire', {
    'j:jeu-foire': 'Cinq piles de suite, et la foire te demande de parier. La pièce a tout oublié ; toi, sauras-tu en faire autant ?',
    'j:jeu-hasard': 'La roue s’est arrêtée trois fois sur le bleu. Va-t-elle changer ? Elle ne se souvient de rien, et n’a pas d’avis.'
  });
  de('s:deuxdes', {
    'j:jeu-hasard': 'Au stand des dés, trente-six lancers sont possibles : avant de choisir un total, compte de combien de façons il peut sortir.',
    'j:jeu-foire': 'Une bille tombe entre des clous, à gauche ou à droite. Le milieu a plus de chemins, comme le sept avec deux dés.'
  });
  de('s:vase', {
    's:pente': 'Quand le vase se resserre, sa courbe grimpe plus fort. Combien plus fort, juste à cet endroit ? C’est la pente qui le dit.',
    'j:jeu-algebre': 'La machine transforme un nombre en un autre, avec une règle. Le vase change l’eau en hauteur, et sa règle est sa forme.',
    'j:jeu-gazette': 'Dans la gazette, une courbe raconte ce qui a changé. Demande-lui toujours : qu’y a-t-il en bas, et sur le côté ?'
  });
  de('s:partdepart', {
    'j:jeu-fractions': 'Un client ne veut que la moitié de sa part de pizza. Coupe-la encore : quelle part de la pizza entière lui donnes-tu ?',
    'j:jeu-patisserie': 'La recette demande un demi-verre, et tu fais un gâteau deux fois plus petit : il faut la moitié d’une moitié.'
  });
  de('s:agrandir', {
    'j:jeu-mesures': 'À l’atelier, remplis la caisse de petits cubes, puis imagine-la deux fois plus grande dans tous les sens.',
    'j:jeu-formes': 'Assemble quatre carrés pareils : tu en obtiens un grand, deux fois plus large. Deux ne suffisent pas.'
  });
  de('s:paver', {
    'j:jeu-formes': 'Triangles, carrés, hexagones : prends les pièces de l’atelier, et cherche celles qui se touchent sans laisser de trou.',
    'j:jeu-pixel': 'Une mosaïque de petits carrés ne laisse aucun trou, car quatre coins droits ferment juste le tour d’un point.',
    'j:jeu-grandes-oeuvres': 'Les pierres d’une vraie mosaïque ne sont pas toutes pareilles : entre elles, il reste de petits joints à remplir.'
  });
  de('s:moyenne', {
    'j:jeu-gazette': 'Fais plusieurs essais au chronomètre, puis nivelle-les : ce qui dépasse remplit les trous, et la ligne se pose à la moyenne.',
    'j:jeu-foire': 'À la foire, des tours de cubes inégales attendent. Prends en haut des grandes, pose sur les petites : la moyenne apparaît.'
  });
  de('s:pente', {
    'j:jeu-gazette': 'Une courbe de journal peut avoir l’air très raide parce qu’on l’a étirée. Lis les nombres avant de croire la pente.',
    'j:jeu-algebre': 'La machine multiplie un nombre par lui-même. Donne-lui deux nombres voisins, et compare ce qui sort : voilà une pente.'
  });
  de('t:viens', {
    'j:jeu-scene': 'Deux mots, et tout change selon ta voix et tes épaules. Entre, et dis « Viens ici » de six façons.'
  });
  de('t:ombres', {
    'j:jeu-scene': 'Une souris plus grande que le chat ? Entre derrière l’écran, et approche-la de la lampe.'
  });
  de('t:masque', {
    'j:jeu-scene': 'Un visage qui ne bouge pas, et pourtant on devine tout. Entre, et fais parler son dos et ses mains.'
  });
  de('t:place', {
    'j:jeu-scene': 'Deux acteurs, un arbre, une lampe. Entre, déplace-les, et regarde ce que le public comprend.'
  });
  de('t:piece', {
    'j:jeu-scene': 'Un faux malade, un faux médecin, et un seul mot : le poumon. Entre, choisis ton rôle, et réponds.'
  });
  de('t:valse', {
    'j:jeu-scene': 'Un, deux, trois, et la salle se met à tourner. Entre dans le bal, et trouve le grand coup.'
  });
  de('t:lion', {
    'j:jeu-scene': 'Dans le lion, il y a deux personnes. Entre dans la fête, et réveille-le au tambour.'
  });
  de('t:samba', {
    'j:jeu-scene': 'On forme un cercle, on tape dans ses mains, et quelqu’un entre au milieu. À toi !'
  });
  de('t:sabar', {
    'j:jeu-scene': 'Le tambour pose une question, et c’est la danseuse qui répond. Entre, et lève les genoux.'
  });
  de('t:flamenco', {
    'j:jeu-scene': 'Douze temps en rond, cinq coups plus forts que les autres. Entre, et trouve-les avec tes mains.'
  });
  de('t:kathak', {
    'j:jeu-scene': 'Des grelots aux chevilles, seize temps, et une statue juste sur UN. Entre dans la cour du palais.'
  });
  de('t:claquettes', {
    'j:jeu-scene': 'Un fer sous la pointe, un fer sous le talon : tes pieds deviennent un tambour. Entre, le plancher t’attend.'
  });
  de('t:bharata', {
    'j:jeu-scene': 'Des genoux en losange, des mains en fleur, des grelots. Entre dans la salle aux piliers, et frappe.'
  });
  de('t:devine', {
    'j:jeu-scene': 'Le rideau est fermé, tu n’as que tes oreilles. Entre, et devine quelle danse se cache derrière.'
  });
  de('t:compose', {
    'j:jeu-scene': 'Quatre cases vides, quatre pas : c’est toi qui décides de l’ordre. Entre, et lève le rideau.'
  });
  de('t:bouge', {
    'j:jeu-scene': 'Un oiseau d’un côté, une cage de l’autre. Entre, fais tourner le disque, et regarde où est l’oiseau.'
  });
  de('t:lampe', {
    'j:jeu-scene': 'Un visage de pierre, une seule lampe. Entre, tourne-la, et fais-en un monstre puis un mystère.'
  });
  de('t:cadre', {
    'j:jeu-scene': 'Léa ne bouge pas, et pourtant elle a l’air perdue, puis géante. Entre, et prends la caméra.'
  });
  de('t:bruit', {
    'j:jeu-scene': 'Au cinéma, le cheval est une noix de coco. Entre chez le bruiteur, et cherche l’objet caché.'
  });
  de('t:ordre', {
    'j:jeu-scene': 'Trois images, et Basile a peur ou devient courageux. Entre, et change-les de place.'
  });
  de('t:visage', {
    'j:jeu-scene': 'Elle a faim, elle est triste ? Entre dans cette vieille expérience, et regarde bien son visage.'
  });
  de('k:terre', {
    'j:jeu-decouvertes': 'Un bâton planté dans le sable, et voilà la Terre mesurée. Entre, et cherche combien de parts font le tour.'
  });
  de('k:chambre', {
    'j:jeu-decouvertes': 'Une pièce toute noire, un trou, et le monde se retourne. Entre, et devine quelle tache va s’éteindre.'
  });
  de('k:prisme', {
    'j:jeu-decouvertes': 'Le verre fabrique-t-il les couleurs ? Entre, attrape une seule couleur, et donne-lui un second prisme.'
  });
  de('k:etoiles', {
    'j:jeu-decouvertes': 'Une étoile qui brille, pâlit, puis brille encore. Entre, et compte les nuits entre deux éclats.'
  });
  de('k:chute', {
    'j:jeu-decouvertes': 'Bronze contre bois : laquelle arrive la première ? Entre, lâche les boules, et mesure avec de l’eau.'
  });
  de('k:ada', {
    'j:jeu-decouvertes': 'Trois cartes à trous, et la machine fait exactement ce que tu as écrit. Entre, et tourne la manivelle.'
  });
  de('k:curie', {
    'j:jeu-decouvertes': 'Un point de lumière glisse sur une règle : la pierre rayonne. Entre, et trouve où se cache l’inconnu.'
  });
  de('k:mains', {
    'j:jeu-decouvertes': 'Une salle où l’on tombe malade, l’autre non. Entre, et ne change qu’une seule chose à la fois.'
  });
  de('k:pois', {
    'j:jeu-decouvertes': 'Le vert a disparu… pour de bon ? Entre dans le jardin de Mendel, et ouvre les gousses.'
  });
  de('k:armoise', {
    'j:jeu-decouvertes': 'Seize siècles qu’un livre donne le secret, et personne ne l’avait bien lu. Entre dans le laboratoire.'
  });
  de('k:pinsons', {
    'j:jeu-decouvertes': 'Une île sans pluie, et des graines dures comme du bois. Entre, laisse passer un an, et regarde les becs.'
  });
  de('k:cygne', {
    'j:jeu-decouvertes': 'Un ballon au long cou, un bouillon, un mois à attendre. Entre, et cherche ce qui le trouble.'
  });
  de('k:dragons', {
    'j:jeu-decouvertes': 'Huit dragons de bronze, huit boules, et la terre qui tremble au loin. Entre, et devine laquelle tombe.'
  });
  de('k:continents', {
    'j:jeu-decouvertes': 'Deux continents se ressemblent comme deux bouts de papier déchiré. Entre, et fais-les glisser l’un contre l’autre.'
  });
  de('k:bonne', {
    'j:jeu-decouvertes': 'Trois expériences, une seule qui répond vraiment. Entre, et choisis comme un savant.'
  });
  /* ---------- écrire, lire, la musique, et cinq idées de lumière et de vie (E4) ---------- */
  de('s:miroir', {
    's:stenope': 'Sur le miroir, la lumière va tout droit puis rebondit ; dans la boîte noire, elle va tout droit et se croise au petit trou.'
  });
  de('s:noir', {
    's:imagesbougent': 'L’œil reçoit la lumière et ne lance rien : au cinéma, il reçoit une image, puis une autre, et le cerveau fait le reste.'
  });
  de('s:couleurs', {
    's:arcenciel': 'Trois lampes ajoutées donnent du blanc. Le prisme fait le chemin inverse : il ouvre le blanc et montre ce qu’il y a dedans.'
  });
  de('s:troiscellules', {
    's:neurone': 'Toutes les cellules ont un dedans et un bord. Le neurone aussi, mais il s’étire en un long fil pour porter un message.'
  });
  de('s:graine', {
    's:horlogeplante': 'La graine attend l’eau et la chaleur pour partir. Plus tard, la plante suit aussi une horloge qu’elle porte en elle.'
  });
  de('s:quimange', {
    's:danse': 'L’abeille mange le nectar des fleurs. Encore faut-il les trouver : celle qui sait le danse aux autres.'
  });
  de('s:pictos', {
    's:rebus': 'Le dessin d’un chat veut dire un chat. La ruse du rébus : garder le dessin, et ne prendre que le bruit de son nom.'
  });
  de('s:rebus', {
    's:vingtsix': 'Dès qu’un signe veut dire un son, on n’a plus besoin de mille dessins : une petite poignée de lettres écrit tout.',
    's:sixpoints': 'La scie ne sert plus qu’à dire « si ». Un signe peut donc avoir n’importe quelle forme, même quelques points sous le doigt.'
  });
  de('s:paquets', {
    's:vingtsix': 'Trois paquets de quatre, c’est trois fois quatre. Vingt-six débuts et vingt-six fins de mot, c’est vingt-six fois vingt-six.',
    's:tempsfort': 'On range des pommes par paquets de trois. On range aussi des coups par trois : le premier de chaque paquet est le plus fort.'
  });
  de('s:vingtsix', {
    's:imprimer': 'Comme tous les mots partagent les mêmes lettres, quelques blocs de métal suffisent, rangés chaque fois autrement.',
    's:deuxsignes': 'Moins de signes, des mots plus longs : avec deux signes au lieu de vingt-six, il suffit de cinq places pour chaque lettre.',
    's:trahit': 'Tous les mots partagent les mêmes lettres, mais pas aussi souvent : le E travaille beaucoup plus que le W.'
  });
  de('s:doubler', {
    's:deuxsignes': 'Une case de plus double les grains de l’échiquier. Une lampe de plus double les messages : 2, 4, 8, 16, 32.'
  });
  de('s:millefois', {
    's:trahit': 'Mille lancers montrent la vraie chance du dé. Mille lettres montrent la vraie place du E, et le code secret ne tient plus.'
  });
  de('s:syllabes', {
    's:sonsmain': 'D’abord on entend les morceaux du mot, puis on cherche quelles lettres s’unissent pour écrire chacun de ces sons.'
  });
  de('s:sonsmain', {
    's:blancs': 'Les lettres se tiennent la main pour faire un son. Les mots, eux, se lâchent la main : entre eux, on laisse un blanc.',
    's:sixpoints': 'Le « c » et le « h » s’unissent sur le papier. Sous le doigt, ce sont des points qui s’unissent pour faire une lettre.'
  });
  de('s:blancs', {
    's:sauts': 'Les blancs montrent où chaque mot commence : l’œil peut donc sauter loin et se poser au bon endroit.'
  });
  de('s:pulsation', {
    's:tempsfort': 'La pulsation donne des coups tous pareils. Appuie plus fort sur un coup de temps en temps, et les voilà rangés en paquets.',
    's:rondes': 'Le coup régulier sert de règle : une note dure un coup, deux coups, ou seulement la moitié d’un coup.',
    's:portee': 'La pulsation avance comme des pas, et la portée les dessine : un pas de plus dans la chanson, un pas de plus vers la droite.'
  });
  de('s:moitie', {
    's:rondes': 'Une brioche se partage en deux moitiés égales. Une ronde aussi : deux blanches, et la durée totale ne change pas.'
  });
  de('s:aigu', {
    's:portee': 'Plus ça tremble vite, plus la note est aiguë. Sur la portée, on n’a plus à compter : plus aigu se dessine plus haut.'
  });
  de('s:tempsfort', {
    's:troisdeux': 'Un paquet de trois dans une main, un paquet de deux dans l’autre : les deux coups forts se retrouvent au début du tour.'
  });
  de('s:rondes', {
    's:troisdeux': 'Couper une ronde en deux est facile. La couper en deux d’une main et en trois de l’autre, voilà le défi.'
  });
  de('s:stenope', {
    'j:jeu-lumiere': 'Au phare, l’ombre et la lumière suivent des lignes droites. Ces mêmes lignes se croisent au petit trou et retournent l’image.',
    'j:jeu-studio': 'Le studio commence par une image. La première machine à faire des images était une boîte noire avec un petit trou.'
  });
  de('s:imagesbougent', {
    'j:jeu-films': 'Au petit cinéma, tout a l’air de bouger. En vrai, ce sont des images arrêtées qui se suivent très vite.',
    'j:jeu-dessin': 'Dessine le même bonhomme trois fois, le bras un peu plus haut à chaque fois : montrés vite, tes dessins disent bonjour.'
  });
  de('s:arcenciel', {
    'j:jeu-lumiere': 'Le phare envoie une lumière blanche. Un morceau de verre bien placé montrerait toutes les couleurs qu’elle cache.',
    'j:jeu-couleurs': 'Mélange toutes les peintures : c’est sombre. Rassemble toutes les couleurs du prisme : c’est blanc !'
  });
  de('s:neurone', {
    'j:jeu-3d-corps': 'Pendant le voyage dans le corps, pense aux longs fils qui préviennent : sans eux, la main ne saurait pas que ça pique.',
    'j:jeu-corps': 'Le corps est une machine dont les parties se parlent. Les neurones portent les messages de l’une à l’autre.'
  });
  de('s:horlogeplante', {
    'j:jeu-potager': 'Au potager, les plantes suivent les saisons et les jours. Même à l’ombre, leur horloge leur dit que le matin arrive.'
  });
  de('s:danse', {
    'j:jeu-3d-abeilles': 'Dans la ruche en 3D, regarde les murs : ils sont debout. C’est là que l’abeille danse le chemin des fleurs.'
  });
  de('s:pictos', {
    'j:jeu-3d-egypte': 'Sur les murs d’Égypte, un oiseau peut vouloir dire un oiseau : certains signes montrent simplement la chose.'
  });
  de('s:rebus', {
    'j:jeu-3d-egypte': 'Beaucoup de dessins d’Égypte ne montrent pas la chose : ils donnent un son, comme dans un rébus.',
    'j:jeu-moulin': 'Au moulin, on assemble des morceaux de mots. Dans un rébus aussi, mais chaque morceau est un dessin que l’on dit.'
  });
  de('s:vingtsix', {
    'j:jeu-moulin': 'Le moulin mélange quelques lettres et trouve plein de mots : la preuve que peu de signes suffisent.',
    'j:jeu-lettres': 'Apprends les vingt-six lettres, et tu tiens les briques de tous les mots, même de ceux qui n’existent pas encore.'
  });
  de('s:imprimer', {
    'j:jeu-moulin': 'Les mêmes lettres, rangées autrement, font un nouveau mot : l’imprimeur le fait avec du métal, et toi au moulin.',
    'j:jeu-orthographe': 'Une lettre mal rangée dans la presse, et cent copies ont la même faute : l’imprimeur chasse les mots avant d’appuyer.'
  });
  de('s:deuxsignes', {
    'j:jeu-robot': 'Le robot suit des ordres très simples. Tout au fond de lui, chaque ordre est une suite de oui et de non.',
    'j:jeu-internet': 'Une photo qui voyage sur internet part découpée en petits oui et non, puis elle se recompose à l’arrivée.',
    'j:jeu-codes': 'Un point, un trait, un silence : avec deux signes et un peu d’ordre, on envoie déjà n’importe quel message.'
  });
  de('s:trahit', {
    'j:jeu-codes': 'À l’agence, le message a l’air perdu. Compte ses lettres : la plus fréquente ouvre la première porte.'
  });
  de('s:syllabes', {
    'j:jeu-lecture': 'Frappe le mot, puis assemble-le à la fabrique : un coup dans les mains, un morceau à écrire.',
    'j:jeu-rythmes': 'Pa-pi-llon : trois coups. Un mot frappé est déjà un petit rythme, prêt pour le carnaval.'
  });
  de('s:sonsmain', {
    'j:jeu-lecture': 'À la fabrique des syllabes, « ch » et « ou » arrivent déjà main dans la main : deux lettres, un seul son.',
    'j:jeu-orthographe': '« Oi », « ai », « ou » : on les entend mal séparés, et c’est là que se cachent beaucoup de fautes.'
  });
  de('s:blancs', {
    'j:jeu-lecture': 'Après les syllabes viennent les mots, puis les phrases : les blancs disent où l’on peut souffler.'
  });
  de('s:sixpoints', {
    'j:jeu-braille': 'Six points sous le doigt, et tout l’alphabet : viens les apprendre, rangée par rangée.',
    'j:jeu-codes': 'Le braille n’est pas un secret, mais c’est un code : chaque dessin de points remplace une lettre.'
  });
  de('s:sauts', {
    'j:jeu-lecture': 'Quand les syllabes sont bien connues, l’œil les prend d’un seul coup et peut sauter plus loin.'
  });
  de('s:pulsation', {
    'j:jeu-rythmes': 'Au carnaval, tout le monde marche sur le même boum : c’est la pulsation qui tient le défilé.'
  });
  de('s:tempsfort', {
    'j:jeu-rythmes': 'Un coup fort tous les deux, et c’est une marche ; tous les trois, et c’est une valse. Au carnaval, choisis.',
    'j:partitions': 'Sur la partition, une barre se dresse avant chaque coup fort : les paquets se voient d’un coup d’œil.'
  });
  de('s:rondes', {
    'j:jeu-solfege': 'Sur le fil, chaque oiseau est une note, et son dessin dit s’il chante longtemps ou très peu.',
    'j:jeu-rythmes': 'Deux petites notes tiennent dans une grande : c’est avec ces moitiés que l’on fabrique les rythmes du carnaval.'
  });
  de('s:portee', {
    'j:jeu-solfege': 'Un fil haut, un fil bas : les oiseaux perchés montrent la mélodie avant même que l’on chante.',
    'j:jeu-melodies': 'Dans la boîte à mélodies, la note qui monte se place plus haut : tu dessines ta chanson en l’inventant.',
    'j:partitions': 'Une vraie partition se lit comme un paysage : on suit les collines du doigt, et la main suit sur le piano.'
  });
  de('s:troisdeux', {
    'j:jeu-rythmes': 'Une main compte trois, l’autre deux : au carnaval, c’est ainsi que deux tambours se croisent sans se perdre.',
    'j:jeu-son': 'Au labo des sons, la quinte est faite de trois tremblements pour deux : c’est ce rythme-là, joué bien plus vite.'
  });
  if (typeof module === 'object' && module.exports) module.exports = RAISONS; else racine.RAISONS = RAISONS;
})(this);
