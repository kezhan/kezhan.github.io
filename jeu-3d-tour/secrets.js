/* Les secrets de la tour : les faits, les calculs et les textes, sans aucun dessin (verifier.js les relit dans Node).
 * Repère du monde : 1 = un mètre, y vers le haut ; -z la Seine (nord-ouest), +z le Champ-de-Mars (sud-est), +x la Bourdonnais (nord-est), -x Grenelle (sud-ouest).
 * Sources : outils-jeux/sources.md, « Les secrets de la tour ». */
(function (racine) {
  'use strict';
  var R = Math.PI / 180, S = {};
  S.HAUT = 330; S.ETAGES = [57.63, 115.73, 276.13]; S.PIED = 124.9; S.ENTRE = 74.24;

  /* ---------- le soleil d'un jour de juin à Paris : h, en heures après midi (heure du soleil) ---------- */
  S.soleil = function (h) {
    var lat = 48.86 * R, dec = 23.44 * R, H = h * 15 * R, se = Math.sin(lat) * Math.sin(dec) + Math.cos(lat) * Math.cos(dec) * Math.cos(H), el = Math.asin(se);
    var a = Math.atan2(Math.cos(dec) * Math.sin(H) / Math.cos(el), (se * Math.sin(lat) - Math.sin(dec)) / (Math.cos(el) * Math.cos(lat)));      // du sud vers l'ouest ; l'ombre part donc du nord vers l'est
    return { el: el, ombre: 1 / Math.tan(el), x: Math.cos(a - 45 * R), z: Math.sin(a - 45 * R) };      // ombre : sa longueur pour un mètre ; x, z : où elle va
  };
  S.heure = function (ombre) { var a = 0, b = 6; for (var i = 0; i < 50; i++) { var m = (a + b) / 2; if (S.soleil(m).ombre < ombre) a = m; else b = m; } return a; };

  /* ---------- une charpente tient-elle ? n nœuds, des barres : il faut 2n − 3 barres qui servent toutes (rang de la matrice de rigidité) ---------- */
  S.rang = function (noeuds, barres) {
    var M = barres.map(function (b) { var l = noeuds.map(function () { return [0, 0]; }), p = noeuds[b[0]], q = noeuds[b[1]], dx = p[0] - q[0], dy = p[1] - q[1]; l[b[0]] = [dx, dy]; l[b[1]] = [-dx, -dy]; return [].concat.apply([], l); });
    var r = 0, w = noeuds.length * 2; for (var c = 0; c < w && r < M.length; c++) { var k = r; for (var i = r; i < M.length; i++) if (Math.abs(M[i][c]) > Math.abs(M[k][c])) k = i; if (!M[k] || Math.abs(M[k][c]) < 1e-7) continue; var t = M[r]; M[r] = M[k]; M[k] = t; for (i = r + 1; i < M.length; i++) { var f = M[i][c] / M[r][c]; for (var j = c; j < w; j++) M[i][j] -= f * M[r][j]; } r++; }
    return r;
  };
  S.tient = function (noeuds, barres) { return S.rang(noeuds, barres) === 2 * noeuds.length - 3; };
  function polygone(n) { var l = [], d = Math.PI / 2 + Math.PI / n; for (var i = 0; i < n; i++) l.push([Math.cos(d + i * 2 * Math.PI / n), Math.sin(d + i * 2 * Math.PI / n)]); return { n: l, b: l.map(function (p, i) { return [i, (i + 1) % n]; }) }; }
  // y vers le bas, comme à l'écran ; les deux derniers indices de « sol » sont les nœuds posés par terre
  S.CHARPENTES = [
    { n: [[-1, -1], [1, -1], [1, 1], [-1, 1]], b: [[0, 1], [1, 2], [2, 3], [3, 0]], sol: [2, 3], faut: 1 },
    { n: [[-3, -1], [-1, -1], [1, -1], [3, -1], [3, 1], [1, 1], [-1, 1], [-3, 1]], b: [[0, 1], [1, 2], [2, 3], [3, 4], [4, 5], [5, 6], [6, 7], [7, 0], [1, 6], [2, 5]], sol: [4, 7], faut: 3 },
    (function () { var p = polygone(6); return { n: p.n, b: p.b, sol: [], faut: 3 }; })()];
  (function () { var c = S.CHARPENTES[2], bas = c.n.map(function (p, i) { return [p[1], i]; }).sort(function (a, b) { return b[0] - a[0]; }); c.sol = [bas[0][1], bas[1][1]]; })();

  /* ---------- les 72 noms, côté par côté, comme sur la tour : en capitales et sans accents ---------- */
  S.NOMS = {
    seine: 'SEGUIN LALANDE TRESCA PONCELET BRESSE LAGRANGE BELANGER CUVIER LAPLACE DULONG CHASLES LAVOISIER AMPERE CHEVREUL FLACHAT NAVIER LEGENDRE CHAPTAL'.split(' '),
    grenelle: 'JAMIN|GAY-LUSSAC|FIZEAU|SCHNEIDER|LE CHATELIER|BERTHIER|BARRAL|DE DION|GOUIN|JOUSSELIN|BROCA|BECQUEREL|CORIOLIS|CAIL|TRIGER|GIFFARD|PERRIER|STURM'.split('|'),
    champ: 'CAUCHY|BELGRAND|REGNAULT|FRESNEL|DE PRONY|VICAT|EBELMEN|COULOMB|POINSOT|FOUCAULT|DELAUNAY|MORIN|HAUY|COMBES|THENARD|ARAGO|POISSON|MONGE'.split('|'),
    bourdonnais: 'PETIET|DAGUERRE|WURTZ|LE VERRIER|PERDONNET|DELAMBRE|MALUS|BREGUET|POLONCEAU|DUMAS|CLAPEYRON|BORDA|FOURIER|BICHAT|SAUVAGE|PELOUZE|CARNOT|LAME'.split('|') };
  S.QUI = ['mathématicien', 'ingénieur : l’eau de Paris', 'chimiste et physicien', 'physicien : la lumière', 'ingénieur', 'ingénieur : le ciment', 'chimiste', 'physicien : l’électricité', 'mathématicien', 'physicien : son pendule montre que la Terre tourne', 'astronome', 'ingénieur', 'il a compris les cristaux', 'ingénieur', 'chimiste', 'astronome et physicien', 'mathématicien', 'mathématicien : la géométrie'];

  /* ---------- les étages : l'escalier, les rivets, la chute, l'horizon, le fer qui grandit ---------- */
  S.MARCHES = [327, 347]; S.MARCHE = S.ETAGES[0] / S.MARCHES[0];                       // 17,6 cm
  S.PIECES = 18038; S.RIVETS = 2500000; S.G = 9.81;
  // une chute avec l'air : m kilos, une surface a (m²), un coefficient c ; rend la hauteur perdue et la vitesse, pas à pas
  S.pasChute = function (o, dt) { o.v += (S.G - .5 * 1.2 * o.c * o.a * o.v * o.v / o.m) * dt; o.h += o.v * dt; o.t += dt; return o; };
  S.limite = function (o) { return Math.sqrt(2 * o.m * S.G / (1.2 * o.c * o.a)); };
  S.boule = function (kg) { var r = Math.cbrt(kg / 7800 / (4 / 3 * Math.PI)); return { m: kg, a: Math.PI * r * r, c: .47, r: r, h: 0, v: 0, t: 0 }; };
  S.BOULES = [1, 10]; S.CAISSE = { kg: 10, c: 1.4, douce: 5 };
  S.caisse = function (a) { return { m: S.CAISSE.kg, a: a, c: S.CAISSE.c, h: 0, v: 0, t: 0 }; };
  S.horizon = function (h) { return 3.57 * Math.sqrt(h); };                               // en kilomètres
  // le dessin de la Terre ronde (bien plus petite que la vraie) : l'œil à la hauteur h voit-il le bateau posé à l'angle a, haut de b ? 0 non, 1 le haut, 2 tout
  S.TERRE = { r: 420, a: .5, b: 16, max: 80 }; S.bateau = function (h) { var T = S.TERRE, k = Math.acos(T.r / (T.r + h)); return k >= T.a ? 2 : k + Math.acos(T.r / (T.r + T.b)) >= T.a ? 1 : 0; };
  S.FER = 300; S.DILATE = 12e-6; S.grandit = function (degres) { return S.FER * degres * S.DILATE; };      // en mètres

  /* ---------- le sable sur la plaque, le vent sur la tour ---------- */
  S.MODES = [[1, 3], [1, 4], [1, 5], [3, 5]]; S.ton = function (m) { return m[0] * m[0] + m[1] * m[1]; };      // plus le dessin est fin, plus le son est aigu
  S.onde = function (m, x, y) { var P = Math.PI, c = Math.cos; return c(m[0] * P * x) * c(m[1] * P * y) - c(m[1] * P * x) * c(m[0] * P * y); };      // de 0 à 1 ; là où elle vaut 0, la plaque ne bouge pas
  S.debout = function (ecart) { return ecart >= 40; };                                  // le dessin fait 128 de haut ; la vraie tour : 125 pour 330, soit 48
  S.premier = function (n) { if (n < 2) return false; for (var i = 2; i * i <= n; i++) if (n % i === 0) return false; return true; }; S.germain = function (n) { return S.premier(n) && S.premier(2 * n + 1); };
  S.TERRAIN = 105 * 68;

  /* ---------- les douze secrets, étage par étage ---------- */
  S.LISTE = [
    { id: 'ombre', groupe: 'Le jardin', lieu: 'Le bâton', nom: 'Le secret de l’ombre', signe: 'Un bâton tout seul, planté dans l’herbe. Pourquoi ?', bouton: 'Regarder le bâton',
      formule: 'hauteur de la tour ÷ hauteur du bâton = ombre de la tour ÷ ombre du bâton', sert: 'Un arbre, un clocher, un immeuble : tout ce qui a une ombre se mesure sans monter dessus.',
      vrai: 'Essaie dehors : plante un bâton d’un mètre bien droit. Quand son ombre fait un mètre aussi, mesure l’ombre d’un arbre avec un grand.',
      niveaux: [
        { q: 'Le bâton et son ombre sont aussi longs l’un que l’autre. Pour la tour, c’est pareil. L’ombre de la tour mesure 330 mètres. Quelle est la hauteur de la tour ?', choix: [165, 330, 660], bon: 330, unite: 'm',
          aide: 'À cette heure-là, chaque chose est aussi haute que son ombre est longue. L’ombre fait 330 mètres : la tour aussi.',
          histoire: 'On raconte que Thalès, un savant grec, a mesuré ainsi une grande pyramide d’Égypte, il y a environ 2 600 ans. Il a attendu l’heure où une ombre est égale à la chose.' },
        { q: 'Il est plus tôt, le soleil est plus haut. Le bâton de 1 mètre fait une ombre de 50 centimètres. La tour mesure 330 mètres. Quelle est la longueur de son ombre ?', bon: 165, unite: 'm',
          aide: '50 centimètres, c’est la moitié d’un mètre. L’ombre est la moitié de la chose : la moitié de 330, c’est 165.',
          histoire: 'Le soleil éclaire le bâton et la tour avec la même pente. Le petit triangle et le grand ont la même forme : c’est tout le secret.' },
        { q: 'Un bâton de 1,50 mètre fait une ombre de 1,20 mètre. L’ombre du sapin mesure 9,60 mètres. Quelle est la hauteur du sapin ?', bon: 12, unite: 'm',
          aide: '9,60 ÷ 1,20 = 8 : le sapin est 8 fois plus grand que le bâton. Alors 8 × 1,50 = 12 mètres.',
          histoire: 'Au collège, cette égalité s’appelle le théorème de Thalès. Tu viens de t’en servir dehors, là où elle est utile.' }] },
    { id: 'triangle', groupe: 'Le jardin', lieu: 'Le cadre qui bouge', nom: 'Le secret du triangle', signe: 'Ce cadre se tord tout seul. La tour, elle, ne se tord pas.', bouton: 'Réparer le cadre',
      formule: 'barres à ajouter = nombre de côtés − 3', sert: 'Les grues, les vélos, les toits et les ponts sont pleins de triangles pour la même raison.',
      vrai: 'Essaie avec des pailles et de la ficelle : un carré s’aplatit, un triangle non.',
      niveaux: [
        { q: 'Pousse le cadre : il se tord. Ajoute une seule barre pour qu’il tienne. Touche deux boulons pour poser une barre.', forme: 0,
          aide: 'Relie deux coins opposés. La barre coupe le carré en deux triangles, et un triangle ne se tord pas.',
          histoire: 'Regarde la tour : du bas jusqu’en haut, ses poutres font des triangles. Et entre les barres, le vent passe.' },
        { q: 'Voici un pont de trois cadres. Fais-le tenir avec le moins de barres possible.', forme: 1,
          aide: 'Chaque carré a besoin de sa diagonale. Trois carrés, trois barres.',
          histoire: 'La tour est faite de 18 038 pièces de fer, tenues par 2 500 000 rivets. Rien de trop : sa charpente pèse 7 300 tonnes.' },
        { q: 'Un hexagone : six côtés. Fais-le tenir avec le moins de barres possible.', forme: 2, puis: { q: 'Triangle : 0 barre. Carré : 1. Six côtés : 3. Et pour une forme à 10 côtés, combien de barres faut-il ajouter ?', bon: 7, unite: 'barres' },
          aide: 'Pars d’un seul boulon et relie-le aux autres : tu découpes tout en triangles. Il faut toujours 3 barres de moins que de côtés : 10 − 3 = 7.',
          histoire: 'Compter les barres avant de construire : c’est ce que font les ingénieurs pour savoir si une charpente tiendra.' }] },
    { id: 'noms', groupe: 'Le jardin', lieu: 'La longue-vue', nom: 'Le secret des noms', signe: 'La longue-vue vise le premier étage. Quelque chose y est écrit en or.', bouton: 'Regarder dedans',
      formule: 'taille vue à 1 mètre = taille vraie ÷ distance en mètres', sert: 'C’est pour cela que la Lune se cache derrière ton pouce.',
      vrai: 'Tends le bras et cache une maison lointaine avec ton pouce. Est-elle plus petite que ton pouce ?',
      niveaux: [
        { q: 'Des noms en lettres d’or ! Glisse pour lire tout ce côté, et touche les noms pour les compter. Combien y en a-t-il ?', choix: [16, 18, 20], bon: 18, unite: 'noms',
          formule: 'nombre en tout = nombre dans un morceau × nombre de morceaux', sert: 'Des fenêtres, des carreaux, des places dans un stade : compte un morceau, puis multiplie.', vrai: 'Essaie : combien de fenêtres sur une façade ? Compte un étage, puis multiplie par le nombre d’étages.',
          aide: 'Touche les noms un par un, de gauche à droite : le numéro s’affiche. Le dernier est MONGE, le numéro 18.',
          histoire: 'Ce sont des savants et des ingénieurs. Gustave Eiffel les a fait écrire tout autour de sa tour pour remercier la science.' },
        { q: 'La tour a quatre côtés, et 18 noms sur chacun. Combien de savants en tout ?', bon: 72, unite: 'noms',
          formule: 'nombre en tout = nombre dans un morceau × nombre de morceaux', sert: 'Des fenêtres, des carreaux, des places dans un stade : compte un morceau, puis multiplie.', vrai: 'Essaie : combien de fenêtres sur une façade ? Compte un étage, puis multiplie par le nombre d’étages.',
          aide: '4 × 18, c’est 4 × 20 moins 4 × 2 : 80 − 8 = 72.',
          histoire: 'Ces 72 savants sont tous des hommes. Sophie Germain, une mathématicienne, n’y était pas. En janvier 2026, Paris a présenté une liste de 72 femmes de science pour écrire aussi leurs noms.' },
        { q: 'Chaque lettre mesure 60 centimètres de haut. Elle est à environ 100 mètres de toi. Sur une vitre à 1 mètre de ton œil, quelle taille aurait-elle ?', bon: 6, unite: 'mm',
          aide: 'La vitre est 100 fois plus près, la lettre y est 100 fois plus petite. 60 centimètres, c’est 600 millimètres : 600 ÷ 100 = 6 millimètres.',
          histoire: 'C’est encore le secret de l’ombre : deux triangles de la même forme, un petit et un grand. Les peintres s’en servent pour dessiner le lointain.' }] },
    { id: 'escalier', groupe: 'Le jardin', lieu: 'L’escalier', nom: 'Le secret de l’escalier', signe: 'Un escalier part vers le ciel. C’est haut comment, une marche ?', bouton: 'Monter',
      formule: 'hauteur = nombre de marches × hauteur d’une marche', sert: 'Un étage, une cave, un clocher : compte les marches, et tu connais la hauteur.', vrai: 'Mesure une marche chez toi avec une règle. Compte les marches, et trouve la hauteur de l’étage.',
      niveaux: [
        { q: 'Monte dix marches, une par une, et regarde la hauteur.', suite: 'Dix marches : 176 centimètres. Et une seule marche, à peu près ?', bon: 18, choix: [8, 18, 80], unite: 'cm', aide: 'Dix marches font presque 180 centimètres. Partage en dix : 18.', histoire: 'De l’herbe au premier étage, il y a 327 marches. Puis encore 347 jusqu’au deuxième. Beaucoup de gens les montent à pied !' },
        { q: 'Dans une maison, il y a 15 marches entre deux étages. Chaque marche mesure 18 centimètres. Quelle est la hauteur en tout ?', bon: 270, unite: 'cm', dessin: 1, aide: '10 marches : 180. Et 5 marches : la moitié, 90. En tout, 180 + 90.', histoire: 'C’est 2 mètres et 70 centimètres. Tu as mesuré un étage sans échelle, juste en comptant.' },
        { q: 'La règle d’un escalier agréable : 2 × hauteur + profondeur = 63 centimètres. La marche est haute de 18. Quelle est sa profondeur ?', bon: 27, unite: 'cm', dessin: 2, formule: '2 × hauteur + profondeur = 63 cm', sert: 'Un escalier trop raide fatigue, un escalier trop plat fait trébucher. 63 centimètres, c’est à peu près le pas d’un grand.', vrai: 'Mesure la hauteur et la profondeur d’une marche avec un grand. Est-ce que la règle marche chez toi ?', aide: '2 × 18 = 36. Combien faut-il ajouter à 36 pour aller à 63 ?', histoire: 'C’est une vieille règle d’architecte, et on s’en sert encore. Elle vient du corps : le pas d’une personne.' }] },
    { id: 'pied', groupe: 'Le jardin', lieu: 'Le clou du milieu', nom: 'Le secret des pieds', signe: 'Un clou, juste au milieu des quatre pieds. Pourquoi sont-ils si loin ?', bouton: 'Regarder les pieds',
      formule: 'des pieds plus écartés = plus difficile à renverser', sert: 'Une chaise, une échelle double, un trépied de photo : ils tiennent parce que leurs pieds s’écartent.', vrai: 'Debout, pieds serrés, demande à un grand de te pousser tout doucement. Puis écarte les pieds. Que sens-tu ?',
      niveaux: [
        { q: 'Le vent souffle fort. Règle les pieds pour que la tour reste debout.', aide: 'Écarte beaucoup les pieds : il faut presque la moitié de la hauteur.', histoire: 'Le vent était le grand souci de Gustave Eiffel. Il a donné aux pieds cette belle courbe en calculant la force du vent à chaque hauteur.' },
        { q: 'Un côté du grand carré mesure 125 mètres. On fait tout le tour des quatre pieds. Combien de mètres ?', bon: 500, unite: 'm', formule: 'tour d’un carré = 4 × un côté', sert: 'Pour une clôture, un ruban autour d’un cadeau ou un cadre, on mesure un seul côté.', vrai: 'Avec tes pas, mesure un côté d’une place ou d’un jardin carré. Devine le tour, puis marche pour vérifier.', aide: '2 × 125 = 250. Et encore deux côtés : 250 de plus.', histoire: '500 mètres : il faut presque dix minutes à petits pas ! Près de la Seine, le sol était plein d’eau. Les ouvriers ont creusé dans de grandes boîtes de fer remplies d’air.' },
        { q: '3, 4 et 5 : avec ces trois longueurs, un coin est bien droit. On mesure 30 mètres d’un côté du coin, et 40 de l’autre. Combien entre les deux bouts ?', bon: 50, unite: 'm', formule: '3, 4 et 5 : le coin est bien droit', sert: 'Les maçons et les menuisiers vérifient ainsi un mur, un terrain ou un meuble.', vrai: 'Dans le coin d’une pièce, avec un grand, mesure 30 centimètres d’un côté et 40 de l’autre. As-tu 50 entre les deux ?', aide: '30, c’est 10 × 3. 40, c’est 10 × 4. Alors le dernier, c’est 10 × 5.', histoire: 'Au collège, cette règle s’appelle le théorème de Pythagore : 3 × 3 + 4 × 4 = 5 × 5. Un carré avec quatre coins droits, et toute la tour monte bien.' }] },
    { id: 'rivets', groupe: 'Le premier étage', lieu: 'Les têtes rondes', nom: 'Le secret du rivet', signe: 'Des petites têtes rondes partout sur le fer. À quoi servent-elles ?', bouton: 'Regarder de près',
      formule: 'nombre en tout = nombre de rangées × nombre dans une rangée', sert: 'Des carreaux, des chaises, des arbres plantés en lignes : on multiplie au lieu de tout compter.', vrai: 'Cherche des rivets sur un vieux pont, une casserole ou un jean. Ce sont de petites têtes rondes.',
      niveaux: [
        { q: 'Pose un rivet pour attacher les deux plaques. Que fais-tu en premier ?', formule: 'le fer chaud est mou et plus long ; en refroidissant, il raccourcit et il serre', sert: 'Le rivet tient tout seul, sans colle et sans écrou. En refroidissant, il serre plus fort que la main.', aide: 'Froid, le fer est trop dur. Il faut d’abord le chauffer, puis le glisser dans le trou, puis taper, et le laisser refroidir.', histoire: 'Il fallait quatre ouvriers pour un rivet : un pour le chauffer, un pour le tenir, un pour former la tête, un pour frapper avec une grosse masse.' },
        { q: 'Sur cette pièce, il y a 7 rangées de 20 rivets. Combien de rivets en tout ?', bon: 140, unite: 'rivets', dessin: 1, aide: '7 × 2 = 14. Donc 7 × 20 = 140.', histoire: 'La tour est faite de 18 038 pièces de fer. En moyenne, il y a bien à peu près 140 rivets par pièce.' },
        { q: 'La tour a environ 18 000 pièces, avec 140 rivets par pièce. Cela fait combien de milliers de rivets ?', bon: 2520, unite: 'milliers', dessin: 2, formule: 'estimer = compter un morceau, arrondir, multiplier', sert: 'On trouve vite un grand nombre, presque juste, sans tout compter.', vrai: 'Combien de grains de riz dans un verre ? Compte une cuillère, puis compte les cuillères.', aide: '18 × 140, c’est 10 × 140 = 1 400, plus 8 × 140 = 1 120.', histoire: '2 520 milliers, c’est deux millions et demi. Et le vrai nombre est 2 500 000 rivets ! Ton calcul est presque parfait.' }] },
    { id: 'peinture', groupe: 'Le premier étage', lieu: 'Le pot de peinture', nom: 'Le secret de la peinture', signe: 'Un pot de peinture, et un fer à moitié peint. C’est juste pour faire joli ?', bouton: 'Prendre le pinceau',
      formule: 'fer + eau + air = rouille', sert: 'Un vélo, un portail, un bateau : la peinture garde le fer loin de l’eau et de l’air.', vrai: 'Mets un clou en fer dans un verre avec un peu d’eau, et un autre dans un verre sec. Regarde-les après une semaine, avec un grand.',
      niveaux: [
        { q: 'Peins toute la plaque avec ton doigt. Puis fais tomber la pluie.', aide: 'La rouille a trouvé les trous ! Repeins là où c’est orange, puis essaie encore.', histoire: 'La rouille mange le fer, petit à petit. La peinture est son imperméable. Voilà pourquoi on repeint toute la tour, tous les sept ans environ.' },
        { q: 'Tous les sept ans, il faut 60 tonnes de peinture. Et en 70 ans, combien de tonnes ?', bon: 600, unite: 'tonnes', formule: 'en tout = nombre de fois × une fois', sert: 'Une petite chose qui revient souvent devient grande : des pas, des pièces dans une tirelire, des gouttes.', vrai: 'Un robinet goutte ? Mets un verre dessous pendant une heure. Combien d’eau en une journée ?', aide: '70 ans, c’est 10 fois 7 ans. Alors 10 fois 60 tonnes.', histoire: 'La tour a trois tons de brun : le plus foncé en bas, le plus clair en haut. De loin, ton œil la voit d’une seule couleur !' },
        { q: '60 millions de grammes de peinture couvrent 250 000 mètres carrés de fer. Combien de grammes pour un seul mètre carré ?', bon: 240, unite: 'g', formule: 'pour un seul = en tout ÷ combien il y en a', sert: 'Ainsi, on sait combien de peinture acheter pour un mur ou une chambre.', vrai: 'Sur un pot de peinture, cherche combien de mètres carrés il couvre. Mesure un mur avec un grand : un pot suffit-il ?', aide: 'Enlève les mêmes zéros des deux côtés : 60 000 ÷ 250. Dans 1 000, il y a 4 fois 250. Alors 60 × 4.', histoire: '250 000 mètres carrés, c’est à peu près 35 grands terrains de football ! Tout ce fer est plié en poutres fines.' }] },
    { id: 'germain', groupe: 'Le premier étage', lieu: 'Le cadre sans nom', nom: 'Le secret du sable', signe: 'Un cadre doré sans nom, et du sable sur une plaque. Qui a-t-on oublié ?', bouton: 'Faire chanter la plaque',
      formule: 'le sable s’arrête là où la plaque ne bouge pas', sert: 'Ceux qui font des violons et des guitares regardent ainsi comment le bois vibre.', vrai: 'Avec un grand, tends un film plastique sur un bol et mets un peu de sel dessus. Chante fort, tout près. Le sel saute !',
      niveaux: [
        { q: 'Chaque son fait un dessin dans le sable. Trouve le son qui dessine le modèle.', aide: 'Va tout doucement du grave vers l’aigu, et regarde le sable.', histoire: 'Sophie Germain a cherché pourquoi le sable fait ces dessins. En 1816, elle a gagné le grand prix de l’Académie des sciences. Aucune femme ne l’avait eu avant elle.' },
        { q: '5 est un nombre premier : on ne peut pas le partager en parts égales. On le double, on ajoute 1 : 11, encore premier ! Lequel fait pareil ?', choix: [7, 11, 13], bon: 11, unite: '', formule: 'premier, et encore premier après × 2 + 1', sert: 'Les grands nombres premiers aident à garder les messages secrets sur les ordinateurs.', vrai: 'Prends 7 haricots, puis 8. Avec lesquels peux-tu faire un rectangle de plusieurs rangées ?', aide: '7 donne 15, et 15 = 3 × 5. 13 donne 27, et 27 = 3 × 9. Ces deux-là se partagent.', histoire: 'Ils s’appellent les nombres premiers de Sophie Germain. À son époque, l’École polytechnique refusait les femmes. Elle a envoyé son travail sous un faux nom : Monsieur Le Blanc.' },
        { q: '11 et 23 sont des nombres premiers de Sophie Germain. Quel est le suivant ?', bon: 29, unite: '', formule: 'premier, et encore premier après × 2 + 1', sert: 'Les grands nombres premiers aident à garder les messages secrets sur les ordinateurs.', vrai: 'Cherche tous les nombres premiers de Sophie Germain jusqu’à 30. Il y en a six !', aide: 'Prends les nombres premiers après 23, un par un. Double, ajoute 1, et regarde si le résultat se partage.', histoire: 'Les 72 noms en or sur la tour sont tous des noms d’hommes. En janvier 2026, on a présenté à Paris une liste de 72 femmes de science, pour écrire leurs noms juste au-dessus. Sophie Germain y est.' }] },
    { id: 'chute', groupe: 'Le deuxième étage', lieu: 'Le grand vide', nom: 'Le secret de la chute', signe: 'Deux boules de fer, une petite et une grande, au-dessus du vide. Laquelle tombe le plus vite ?', bouton: 'Faire l’expérience',
      formule: 'petite ou grande, une boule de fer tombe aussi vite', sert: 'Ce n’est pas le poids qui fait tomber plus vite. C’est l’air qui freine, et surtout ce qui est léger et large.', vrai: 'Debout sur le sol, lâche en même temps une feuille à plat et une feuille en boule. C’est le même papier ! On ne lâche jamais rien d’une fenêtre.',
      niveaux: [
        { q: 'La grande boule est dix fois plus lourde. On les lâche ensemble. Laquelle arrive en bas la première ?', aide: 'Regarde bien les deux boules pendant la chute : elles restent presque côte à côte.', histoire: 'Presque ensemble, après 5 secondes ! La petite est juste un peu plus freinée par l’air. En 1903, Gustave Eiffel laissait tomber des objets d’ici, le long d’un câble, pour étudier l’air qui freine.' },
        { q: 'Cette caisse doit se poser doucement : 5 mètres par seconde, pas plus. Choisis la toile, puis lâche.', formule: 'toile plus grande = plus d’air à pousser = chute plus lente', sert: 'Un parachute, une graine de pissenlit, un écureuil volant : ils tombent doucement parce qu’ils sont larges et légers.', vrai: 'Fais un parachute avec un mouchoir, quatre ficelles et un petit jouet. Essaie avec un mouchoir plus grand.', aide: 'Trop vite ! Prends une toile plus grande : elle doit pousser plus d’air.', histoire: 'Au début, la caisse accélère. Puis l’air pousse aussi fort que son poids, et la vitesse ne change plus. C’est la vitesse limite.' },
        { q: 'Sans l’air, une chose qui tombe gagne 10 mètres par seconde, à chaque seconde. À quelle vitesse va-t-elle après 4 secondes ?', bon: 40, unite: 'm par s', dessin: 2, formule: 'vitesse ≈ 10 × secondes de chute', sert: 'Voilà pourquoi une petite chute fait un peu mal, et une grande est très dangereuse.', vrai: 'Lâche une balle dans ta main, de tout près, puis de plus haut. Sens-tu la différence ?', aide: 'Après 1 seconde : 10. Après 2 secondes : 20. Continue jusqu’à 4.', histoire: '40 mètres par seconde, c’est 144 kilomètres à l’heure, plus vite qu’une voiture sur l’autoroute ! Eiffel a mesuré des vitesses comme celle-là.' }] },
    { id: 'maquette', groupe: 'Le deuxième étage', lieu: 'La petite tour', nom: 'Le secret des cubes', signe: 'Une tour haute comme une bouteille, et des cubes. Combien pèse-t-elle ?', bouton: 'Prendre les cubes',
      formule: 'deux fois plus grand dans tous les sens = 2 × 2 × 2 fois plus lourd', sert: 'Voilà pourquoi un éléphant a de grosses pattes, et une fourmi des pattes toutes fines.', vrai: 'Avec des morceaux de sucre ou des briques toutes pareilles, construis un cube deux fois plus grand. Compte-les.',
      niveaux: [
        { q: 'Voici un petit cube. On en veut un deux fois plus haut, deux fois plus large et deux fois plus profond. Combien de petits cubes en tout ?', aide: 'Il manque l’étage du dessus ! 4 cubes en bas, et encore 4 en haut.', histoire: 'Deux fois plus grand, et pourtant huit fois plus lourd ! La taille et le poids ne grandissent pas pareil.' },
        { q: 'Et un cube trois fois plus grand dans tous les sens ? Combien de petits cubes en tout ?', bon: 27, unite: 'cubes', formule: 'trois fois plus grand = 3 × 3 × 3 fois plus lourd', aide: 'Un étage : 3 rangées de 3, donc 9 cubes. Et il y a 3 étages.', histoire: 'Pour connaître le poids d’une statue, un sculpteur peut peser une petite copie de la même matière, puis multiplier trois fois.' },
        { q: 'La vraie charpente pèse 7 300 tonnes. Cette petite tour est mille fois plus petite dans tous les sens. Si elle est pareille, combien de grammes pèse-t-elle ?', choix: [7, 700, 7000], bon: 7, unite: 'g', formule: 'mille fois plus petit = 1000 × 1000 × 1000 fois plus léger', aide: 'Divise par 1000, trois fois. 7 300 tonnes, puis 7 300 kilos, puis 7 300 grammes, puis…', histoire: 'Environ 7 grammes : le poids d’une pièce de 1 euro ! La tour est immense, mais elle est surtout faite de vide.' }] },
    { id: 'horizon', groupe: 'Le sommet', lieu: 'Le bout du monde', nom: 'Le secret de l’horizon', signe: 'Là-bas, le ciel touche la terre. Jusqu’où voit-on, d’ici ?', bouton: 'Regarder au loin',
      formule: 'plus on monte, plus l’horizon s’éloigne', sert: 'Voilà pourquoi les phares et les postes de guet sont si hauts.', vrai: 'Au bord de la mer, regarde un bateau qui s’en va. Qu’est-ce qui disparaît en premier : le bas ou le haut ?',
      niveaux: [
        { q: 'La Terre est ronde, et elle cache le bateau. Monte jusqu’à le voir en entier.', aide: 'La ligne jaune touche encore la mer avant le bateau. Monte plus haut.', histoire: 'Tu as vu d’abord le haut de la voile, puis tout le bateau. Les marins l’avaient remarqué il y a très longtemps : la mer est courbe. Sur le dessin, la Terre est bien trop petite !' },
        { q: 'À 69 mètres, on voit à 30 kilomètres. Quatre fois plus haut, on voit deux fois plus loin. Et à 276 mètres ?', bon: 60, unite: 'km', dessin: 1, formule: 'quatre fois plus haut = deux fois plus loin', aide: '4 × 69 = 276 : c’est quatre fois plus haut. Alors on voit deux fois 30 kilomètres.', histoire: 'Par temps très clair, on voit donc à environ 60 kilomètres du sommet de la tour. Souvent, la brume cache la fin.' },
        { q: 'À 276 mètres, on voit à 60 kilomètres. À quelle hauteur faut-il monter pour voir deux fois plus loin ?', bon: 1104, unite: 'm', dessin: 2, formule: 'quatre fois plus haut = deux fois plus loin', aide: 'Deux fois plus loin, c’est quatre fois plus haut : 4 × 276.', histoire: 'Plus de 1 000 mètres ! Aucune tour du monde n’est aussi haute. Il faut une montagne, ou un avion.' }] },
    { id: 'grandir', groupe: 'Le sommet', lieu: 'La chaleur', nom: 'Le secret du fer', signe: 'Un grand thermomètre, tout en haut. Pourquoi surveiller la chaleur ici ?', bouton: 'Réchauffer la tour',
      formule: 'allongement = longueur × degrés de plus × 0,000012', sert: 'Les rails, les ponts et les fils électriques changent aussi de longueur. On leur laisse un peu de place.', vrai: 'Un couvercle en métal est coincé sur un bocal ? Avec un grand, passe-le sous l’eau chaude : il s’élargit et il s’ouvre.',
      niveaux: [
        { q: 'C’est l’hiver, il fait 0 degré. Réchauffe la tour jusqu’à 40 degrés, et regarde la règle.', suite: 'De combien la tour a-t-elle grandi ?', bon: 14, choix: [1, 14, 140], unite: 'cm', formule: 'quand le fer chauffe, il grandit un peu', aide: 'Regarde le bout de la tige sur la règle : il est juste avant le 15.', histoire: 'La tour est plus grande l’été que l’hiver, d’environ la longueur de ta main. Tout le fer grandit, même une cuillère, mais trop peu pour le voir.' },
        { q: 'Quand il fait 10 degrés de plus, 100 mètres de fer grandissent de 12 millimètres. Et les 300 mètres de la tour ?', bon: 36, unite: 'mm', dessin: 1, aide: '300, c’est 3 fois 100. Alors 3 × 12 millimètres.', histoire: 'Chaque morceau grandit un peu, et tout s’ajoute. C’est pour cela qu’une longue chose grandit plus qu’une petite.' },
        { q: 'Pour 10 degrés de plus, la tour grandit de 36 millimètres. Et pour 40 degrés de plus ?', bon: 144, unite: 'mm', dessin: 2, vrai: 'Sur un pont, depuis le trottoir et avec un grand, cherche la fente en métal entre le pont et la route. Elle laisse le pont grandir.', aide: '40, c’est 4 fois 10. Alors 4 × 36 : 4 × 30 = 120, et 4 × 6 = 24.', histoire: '144 millimètres, c’est un peu plus de 14 centimètres : ce que tu as lu sur la règle ! Au soleil, un seul côté chauffe, et la tour se penche un tout petit peu.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
