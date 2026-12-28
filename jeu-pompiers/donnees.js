// La caserne des pompiers : tout ce que le jeu sait, en données. Huit missions à 4 ans, neuf à 7 ans.
// Les consignes suivent les conseils courants des pompiers français : on prévient un adulte, on sort, on appelle (18 ou 112).
// Sortes de manches : choix (une question, des réponses), tri (ranger des cartes dans des cases), ordre (remettre dans l'ordre),
// piece (une pièce de la maison à sécuriser), lance (viser et arroser), echelle (sauver le chat), plan (tracer le chemin).
// verifier.js (node) relit tout ce fichier et contrôle que chaque défi a une solution juste.
(function () {
  'use strict';
  var M = { MISSIONS: { 4: [], 7: [] } };

  /* ───────── les pièces de la maison : fond de 120 sur 100 ; d : danger ; m : 'r' seulement à ranger (4 ans), 'c' seulement à chercher (7 ans) ───────── */
  M.PIECES = {
    cuisine: { nom: 'la cuisine', haut: [84, 4], objets: [
      { id: 'casserole', img: 'casserole', x: 4, y: 30, s: 20, d: 1, m: 'c', mot: 'La casserole', dit: 'Le manche de la casserole dépasse : on peut l’accrocher et tout renverser. On le tourne vers le mur.' },
      { id: 'torchon', img: 'torchon', x: 24, y: 33, s: 16, d: 1, m: 'c', mot: 'Le torchon', dit: 'Un torchon posé près de la plaque peut prendre feu. On le range loin du feu.' },
      { id: 'multiprise', img: 'multiprise', x: 50, y: 33, s: 18, d: 1, m: 'c', mot: 'La multiprise', dit: 'Trop d’appareils sur la même multiprise : elle chauffe et peut prendre feu.' },
      { id: 'couteau', img: 'couteau', x: 84, y: 45, s: 18, d: 1, mot: 'Le couteau', dit: 'Un couteau au bord de la table : ça coupe. Il se range hors de portée.' },
      { id: 'produit', img: 'produit', x: 56, y: 76, s: 20, d: 1, mot: 'Le produit ménager', dit: 'Le produit ménager est un poison. Il se range en hauteur, dans un placard fermé.' },
      { id: 'allumettes', img: 'allumettes', x: 32, y: 79, s: 18, d: 1, m: 'r', mot: 'Les allumettes', dit: 'Les allumettes peuvent mettre le feu. Elles se rangent tout en haut.' },
      { id: 'pomme', img: 'pomme', x: 102, y: 45, s: 16, mot: 'La pomme', dit: 'La pomme, miam ! Pas de danger.' },
      { id: 'doudou', img: 'doudou', x: 8, y: 78, s: 20, m: 'r', mot: 'Le doudou', dit: 'Le doudou est tout doux. Pas de danger.' },
      { id: 'cubes', img: 'cubes', x: 94, y: 78, s: 18, m: 'r', mot: 'Les cubes', dit: 'Les cubes, c’est pour jouer. Pas de danger.' },
      { id: 'plante', img: 'plante', x: 92, y: 74, s: 20, m: 'c', mot: 'La plante', dit: 'La plante verte, on la regarde sans la goûter. Pas de danger ici.' }
    ] },
    sdb: { nom: 'la salle de bain', haut: [6, 4], objets: [
      { id: 'robinet', img: 'robinet', x: 3, y: 31, s: 20, d: 1, m: 'c', mot: 'Le robinet d’eau chaude', dit: 'L’eau très chaude brûle la peau. Un adulte règle la température avant le bain.' },
      { id: 'seche', img: 'seche', x: 34, y: 32, s: 20, d: 1, m: 'c', mot: 'Le sèche-cheveux', dit: 'Un appareil électrique près de l’eau : danger ! On le débranche et on le range loin de la baignoire.' },
      { id: 'medicaments', img: 'medicaments', x: 80, y: 31, s: 17, d: 1, mot: 'Les médicaments', dit: 'Les médicaments ne sont pas des bonbons. Ils se rangent en hauteur, dans une armoire fermée.' },
      { id: 'flaque', img: 'flaque', x: 22, y: 78, s: 22, d: 1, m: 'c', mot: 'La flaque d’eau', dit: 'Sur un sol mouillé, on glisse. On essuie tout de suite.' },
      { id: 'produit', img: 'produit', x: 96, y: 76, s: 20, d: 1, mot: 'L’eau de Javel', dit: 'Un produit dangereux par terre : il se range en hauteur, dans un placard fermé.' },
      { id: 'rasoir', img: 'rasoir', x: 36, y: 33, s: 17, d: 1, m: 'r', mot: 'Le rasoir', dit: 'Le rasoir coupe. Il se range tout en haut.' },
      { id: 'canard', img: 'canard', x: 50, y: 80, s: 17, mot: 'Le canard', dit: 'Le canard du bain, coin-coin ! Pas de danger.' },
      { id: 'serviette', img: 'serviette', x: 58, y: 12, s: 22, mot: 'La serviette', dit: 'La serviette est toute douce. Pas de danger.' },
      { id: 'brosse', img: 'brosse', x: 101, y: 31, s: 16, mot: 'La brosse à dents', dit: 'La brosse à dents, c’est pour avoir de belles dents. Pas de danger.' }
    ] },
    salon: { nom: 'le salon', haut: [84, 4], objets: [
      { id: 'bougie', img: 'bougie', x: 74, y: 52, s: 20, d: 1, mot: 'La bougie', dit: 'La flamme de la bougie brûle. C’est un adulte qui l’éteint et la range.' },
      { id: 'briquet', img: 'briquet', x: 30, y: 42, s: 17, d: 1, mot: 'Le briquet', dit: 'Le briquet fait du feu. Il se range tout en haut.' },
      { id: 'ciseaux', img: 'ciseaux', x: 46, y: 81, s: 17, d: 1, mot: 'Les ciseaux pointus', dit: 'Les ciseaux pointus coupent et piquent. Ils se rangent tout en haut.' },
      { id: 'coussin', img: 'coussin', x: 8, y: 40, s: 20, mot: 'Le coussin', dit: 'Le coussin est tout mou. Pas de danger.' },
      { id: 'livre', img: 'livre', x: 96, y: 54, s: 17, mot: 'Le livre', dit: 'Le livre, c’est pour les histoires. Pas de danger.' },
      { id: 'ballon', img: 'ballon', x: 14, y: 81, s: 17, mot: 'Le ballon', dit: 'Le ballon, c’est pour jouer. Pas de danger.' },
      { id: 'cubes', img: 'cubes', x: 86, y: 81, s: 17, mot: 'Les cubes', dit: 'Les cubes, c’est pour jouer. Pas de danger.' }
    ] },
    chambre: { nom: 'la chambre', haut: [84, 4], objets: [
      { id: 'medicaments', img: 'medicaments', x: 66, y: 41, s: 17, d: 1, mot: 'Les médicaments', dit: 'Les médicaments ne sont pas des bonbons. Ils se rangent tout en haut.' },
      { id: 'punaise', img: 'punaise', x: 44, y: 81, s: 17, d: 1, mot: 'La punaise', dit: 'La punaise pique. Elle se range tout en haut, dans sa boîte.' },
      { id: 'sac', img: 'sac', x: 18, y: 80, s: 18, d: 1, mot: 'Le sac en plastique', dit: 'On ne joue jamais avec un sac en plastique : il peut empêcher de respirer. Il se range en haut.' },
      { id: 'doudou', img: 'doudou', x: 28, y: 38, s: 20, mot: 'Le doudou', dit: 'Le doudou est tout doux. Pas de danger.' },
      { id: 'voiturette', img: 'voiturette', x: 70, y: 82, s: 17, mot: 'La petite voiture', dit: 'La petite voiture, c’est pour jouer. Pas de danger.' },
      { id: 'livre', img: 'livre', x: 42, y: 6, s: 16, mot: 'Le livre', dit: 'Le livre, c’est pour les histoires. Pas de danger.' },
      { id: 'ballon', img: 'ballon', x: 96, y: 46, s: 17, mot: 'Le ballon', dit: 'Le ballon, c’est pour jouer. Pas de danger.' }
    ] },
    garage: { nom: 'le garage', haut: null, objets: [
      { id: 'peinture', img: 'peinture', x: 8, y: 33, s: 18, d: 1, mot: 'Le pot de peinture', dit: 'Un pot de peinture ouvert : ses vapeurs sont nocives. On le referme et on le range en hauteur.' },
      { id: 'essence', img: 'essence', x: 56, y: 76, s: 20, d: 1, mot: 'Le bidon d’essence', dit: 'L’essence s’enflamme très facilement. Le bidon reste fermé, loin de toute flamme et des enfants.' },
      { id: 'scie', img: 'scie', x: 28, y: 80, s: 18, d: 1, mot: 'La scie', dit: 'Un outil coupant qui traîne par terre : on le raccroche au mur après usage.' },
      { id: 'echelle', img: 'echelleBois', x: 82, y: 38, s: 34, d: 1, mot: 'L’échelle', dit: 'Une échelle mal posée peut glisser. On n’y grimpe jamais sans un adulte.' },
      { id: 'cable', img: 'cable', x: 4, y: 80, s: 20, d: 1, mot: 'Le fil abîmé', dit: 'Un fil électrique abîmé peut donner une décharge ou mettre le feu. On n’y touche pas : on prévient un adulte.' },
      { id: 'arrosoir', img: 'arrosoir', x: 30, y: 33, s: 17, mot: 'L’arrosoir', dit: 'L’arrosoir est bien rangé sur l’établi. Pas de danger.' },
      { id: 'ballon', img: 'ballon', x: 96, y: 80, s: 16, mot: 'Le ballon', dit: 'Le ballon ne risque rien. Pas de danger.' }
    ] },
    jardin: { nom: 'le jardin', haut: null, objets: [
      { id: 'barbecue', img: 'barbecue', x: 6, y: 48, s: 26, d: 1, mot: 'Le barbecue', dit: 'Le barbecue brûle, même après le repas. On reste loin, et on n’y verse jamais de liquide.' },
      { id: 'piscine', img: 'piscine', x: 60, y: 60, s: 38, d: 1, mot: 'La piscine', dit: 'Une piscine sans barrière : on ne s’en approche jamais sans un adulte, même si on sait nager.' },
      { id: 'secateur', img: 'secateur', x: 38, y: 80, s: 17, d: 1, mot: 'Le sécateur', dit: 'Le sécateur coupe très fort. Il se range fermé, hors de portée.' },
      { id: 'tondeuse', img: 'tondeuse', x: 99, y: 44, s: 20, d: 1, mot: 'La tondeuse', dit: 'La lame de la tondeuse coupe. On ne s’en approche jamais quand elle tourne.' },
      { id: 'rateau', img: 'rateau', x: 34, y: 56, s: 18, d: 1, mot: 'Le râteau', dit: 'Un râteau posé dents en l’air : on peut marcher dessus. On le range debout, dents contre le mur.' },
      { id: 'ballon', img: 'ballon', x: 12, y: 80, s: 17, mot: 'Le ballon', dit: 'Le ballon, c’est pour jouer. Pas de danger.' },
      { id: 'fleur', img: 'fleur', x: 102, y: 78, s: 17, mot: 'La fleur', dit: 'La jolie fleur, on la regarde sans la goûter. Pas de danger ici.' }
    ] }
  };
  M.objetsDe = function (piece, mode) { var c = mode === 'ranger' ? 'r' : 'c'; return M.PIECES[piece].objets.filter(function (o) { return !o.m || o.m === c; }); };

  /* ───────── les plans d'évacuation : des cases, des murs fins. D : départ, S : une sortie, F : fumée, A : ascenseur, E : escalier, o : dehors, R : point de rassemblement ───────── */
  M.PLANS = {
    maison: { nom: 'la maison', lignes: [
      '+-+-+-+-+-+-+',
      '|D  |   |o o|',
      '+ + + + + + +',
      '|   |   |o o|',
      '+ +-+-+ + + +',
      '|      S o o|',
      '+-+ + +-+ + +',
      '|   |   |o R|',
      '+-+-+-+-+-+-+'] },
    fumee: { nom: 'la maison enfumée', lignes: [
      '+-+-+-+-+-+-+',
      '|D  |   |   |',
      '+-+ +-+ +-+ +',
      '|    F      |',
      '+ +-+-+ +-+ +',
      '|S  |   |  S|',
      '+ +-+-+-+-+ +',
      '|o o o o o R|',
      '+-+-+-+-+-+-+'] },
    immeuble: { nom: 'l’appartement', lignes: [
      '+-+-+-+-+-+-+',
      '|D  |   |  A|',
      '+ + + + + +-+',
      '|    F  |   |',
      '+ +-+-+ + + +',
      '|   |  S    |',
      '+ + +-+ + + +',
      '|       |  E|',
      '+-+-+-+-+-+ +',
      '|o o o R o o|',
      '+-+-+-+-+-+-+'] },
    grande: { nom: 'la grande maison', lignes: [
      '+-+-+-+-+-+-+-+',
      '|     |    S o|',
      '+ + + + +-+ + +',
      '| |   |F    |o|',
      '+ +-+ +-+ + + +',
      '|           |R|',
      '+ +-+ + +-+-+ +',
      '| |   |  F S o|',
      '+ + + +-+-+ + +',
      '|D    |     |o|',
      '+-+-+-+-+-+-+-+'] }
  };
  // lit un plan : { w, h, cases[y][x], ouvert(x, y, dx, dy), depart, but }
  M.lirePlan = function (id) {
    var p = M.PLANS[id], l = p.lignes, h = (l.length - 1) / 2, w = (l[0].length - 1) / 2, cases = [], x, y, depart = null, but = null;
    for (y = 0; y < h; y++) { cases.push([]); for (x = 0; x < w; x++) { var c = l[2 * y + 1].charAt(2 * x + 1); cases[y].push(c); if (c === 'D') depart = [x, y]; if (c === 'R') but = [x, y]; } }
    return { id: id, w: w, h: h, cases: cases, depart: depart, but: but,
      ouvert: function (x, y, dx, dy) {
        var nx = x + dx, ny = y + dy; if (nx < 0 || ny < 0 || nx >= w || ny >= h || Math.abs(dx) + Math.abs(dy) !== 1) return false;
        return l[2 * y + 1 + dy].charAt(2 * x + 1 + dx) === ' ';
      } };
  };
  // le plus court chemin du départ au point de rassemblement ; interdits : les cases qu'on ne traverse pas ('FA' : fumée et ascenseur)
  M.chemin = function (plan, interdits) {
    var vu = {}, file = [[plan.depart]], pas = [[1, 0], [-1, 0], [0, 1], [0, -1]];
    vu[plan.depart.join(',')] = 1;
    while (file.length) {
      var ch = file.shift(), c = ch[ch.length - 1];
      if (c[0] === plan.but[0] && c[1] === plan.but[1]) return ch;
      for (var i = 0; i < 4; i++) {
        var nx = c[0] + pas[i][0], ny = c[1] + pas[i][1];
        if (!plan.ouvert(c[0], c[1], pas[i][0], pas[i][1]) || vu[nx + ',' + ny] || interdits.indexOf(plan.cases[ny][nx]) >= 0) continue;
        vu[nx + ',' + ny] = 1; file.push(ch.concat([[nx, ny]]));
      }
    }
    return null;
  };

  /* ───────── les pictogrammes de danger des produits (les losanges rouges) ───────── */
  M.PICTOS = [
    { id: 'explosif', mot: 'Explosif : il peut exploser', savoir: 'Explosif : ce produit peut exploser avec un choc, une flamme ou la chaleur. Exemple : les feux d’artifice.' },
    { id: 'inflammable', mot: 'Inflammable : il prend feu très vite', savoir: 'Inflammable : ce produit prend feu très facilement. Exemples : l’essence, l’alcool à brûler.' },
    { id: 'comburant', mot: 'Comburant : il fait brûler plus fort', savoir: 'Comburant : ce produit attise le feu, il fait brûler plus fort. Exemple : certains produits pour la piscine.' },
    { id: 'gaz', mot: 'Gaz sous pression', savoir: 'Gaz sous pression : la bouteille peut éclater si elle chauffe. Exemple : la bouteille de gaz.' },
    { id: 'corrosif', mot: 'Corrosif : il ronge la peau et les yeux', savoir: 'Corrosif : ce produit ronge la peau, les yeux et même les métaux. Exemple : le déboucheur de tuyaux.' },
    { id: 'toxique', mot: 'Toxique : c’est un poison', savoir: 'Toxique : ce produit empoisonne vite, même en toute petite quantité.' },
    { id: 'nocif', mot: 'Nocif ou irritant : il pique, il gratte', savoir: 'Nocif ou irritant : ce produit irrite la peau, les yeux ou la gorge. Exemple : beaucoup de lessives.' },
    { id: 'sante', mot: 'Très dangereux pour la santé, à la longue', savoir: 'Ce produit peut rendre gravement malade, parfois bien plus tard. Exemple : le white-spirit.' },
    { id: 'environnement', mot: 'Dangereux pour la nature', savoir: 'Dangereux pour l’environnement : ce produit pollue l’eau et fait du mal aux animaux. On ne le jette jamais dans l’évier.' }
  ];
  /* ───────── le matériel du camion ───────── */
  M.OUTILS = [
    { img: 'lance', nom: 'La lance', pour: 'projeter l’eau sur le feu', savoir: 'La lance se règle : un jet droit pour viser loin, une pluie fine pour se protéger de la chaleur.' },
    { img: 'tuyau', nom: 'Le tuyau', pour: 'amener l’eau jusqu’à la lance', savoir: 'Les tuyaux se branchent bout à bout, du camion ou de la borne d’incendie jusqu’à la lance.' },
    { img: 'grandeEchelle', nom: 'La grande échelle', pour: 'atteindre les étages et les toits', savoir: 'La grande échelle peut monter à 30 mètres : à peu près dix étages.' },
    { img: 'casque', nom: 'Le casque', pour: 'protéger la tête', savoir: 'Le casque protège des chocs et de la chaleur. Sa visière protège les yeux.' },
    { img: 'ari', nom: 'L’appareil respiratoire', pour: 'respirer de l’air pur dans la fumée', savoir: 'Dans la bouteille, il y a de l’air comprimé. Le pompier le respire à travers son masque.' },
    { img: 'hache', nom: 'La hache', pour: 'ouvrir une porte bloquée', savoir: 'Avec la hache et d’autres outils, les pompiers ouvrent un passage quand une porte est bloquée.' },
    { img: 'radio', nom: 'La radio', pour: 'parler avec le reste de l’équipe', savoir: 'Grâce à la radio, les pompiers restent en contact, même quand ils ne se voient pas.' },
    { img: 'lampe', nom: 'La lampe', pour: 'voir dans le noir et la fumée', savoir: 'Dans la fumée, on ne voit presque rien : chaque pompier porte une lampe.' },
    { img: 'gyro', nom: 'Le gyrophare et la sirène', pour: 'demander le passage sur la route', savoir: 'Lumière bleue et sirène : les autres véhicules s’écartent pour laisser passer les secours.' },
    { img: 'gants', nom: 'Les gants', pour: 'protéger les mains de la chaleur', savoir: 'Les gants des pompiers résistent à la chaleur et aux coupures.' },
    { img: 'extincteur', nom: 'L’extincteur', pour: 'éteindre un tout petit feu sans tuyau', savoir: 'L’extincteur sert aux adultes, sur un tout petit feu qui démarre. Sinon, on sort et on appelle le 18.' }
  ];

  /* ═════════════════════════ 4 ANS ═════════════════════════ */
  var DANGER = [
    { img: 'allumettes', mot: 'Les allumettes', bac: 'non', aide: 'Les allumettes peuvent mettre le feu. Danger : on n’y touche pas.' },
    { img: 'briquet', mot: 'Le briquet', bac: 'non', aide: 'Le briquet fait du feu. Danger : on n’y touche pas.' },
    { img: 'couteau', mot: 'Le couteau', bac: 'non', aide: 'Le couteau coupe. Danger : on n’y touche pas.' },
    { img: 'casserole', mot: 'La casserole chaude', bac: 'non', aide: 'La casserole chaude brûle. Danger : on n’y touche pas.' },
    { img: 'fer', mot: 'Le fer à repasser', bac: 'non', aide: 'Le fer à repasser brûle. Danger : on n’y touche pas.' },
    { img: 'medicaments', mot: 'Les médicaments', bac: 'non', aide: 'Les médicaments ne sont pas des bonbons. C’est un adulte qui les donne.' },
    { img: 'produit', mot: 'Le produit pour nettoyer', bac: 'non', aide: 'Le produit pour nettoyer est un poison. Danger : on n’y touche pas.' },
    { img: 'prise', mot: 'La prise électrique', bac: 'non', aide: 'On ne met jamais les doigts dans la prise électrique. Danger !' },
    { img: 'bougie', mot: 'La bougie allumée', bac: 'non', aide: 'La flamme de la bougie brûle. Danger : on n’y touche pas.' },
    { img: 'verreCasse', mot: 'Le verre cassé', bac: 'non', aide: 'Le verre cassé coupe. Danger : on n’y touche pas.' },
    { img: 'doudou', mot: 'Le doudou', bac: 'oui', aide: 'Le doudou est tout doux. Pas de danger : tu peux jouer avec.' },
    { img: 'ballon', mot: 'Le ballon', bac: 'oui', aide: 'Le ballon, c’est pour jouer. Pas de danger.' },
    { img: 'livre', mot: 'Le livre', bac: 'oui', aide: 'Le livre, c’est pour les histoires. Pas de danger.' },
    { img: 'cubes', mot: 'Les cubes', bac: 'oui', aide: 'Les cubes, c’est pour jouer. Pas de danger.' },
    { img: 'voiturette', mot: 'La petite voiture', bac: 'oui', aide: 'La petite voiture, c’est pour jouer. Pas de danger.' },
    { img: 'coussin', mot: 'Le coussin', bac: 'oui', aide: 'Le coussin est tout mou. Pas de danger.' },
    { img: 'pomme', mot: 'La pomme', bac: 'oui', aide: 'La pomme, miam ! Pas de danger.' },
    { img: 'canard', mot: 'Le canard du bain', bac: 'oui', aide: 'Le canard du bain, coin-coin ! Pas de danger.' }
  ];
  var BACS_DANGER = [{ id: 'oui', mot: 'Pas de danger', img: 'pouce' }, { id: 'non', mot: 'Danger !', img: 'stop' }];
  M.MISSIONS[4].push({
    id: 'danger', nom: 'Danger ou pas ?', ico: 'stop', teinte: '#ffd9d2',
    retenir: 'Ce qui brûle, coupe ou empoisonne : je n’y touche pas, et j’appelle un adulte.',
    manches: [
      { t: 'tri', n: 4, bacs: BACS_DANGER, items: DANGER, txt: 'Danger, ou pas de danger ?',
        dire: 'Regarde bien l’objet. S’il n’est pas dangereux, touche le pouce vert. S’il est dangereux, touche la main rouge.', savoir: 'Bravo ! Tu sais reconnaître ce qui est dangereux.' },
      { t: 'tri', n: 5, bacs: BACS_DANGER, items: DANGER, txt: 'Encore ! Danger, ou pas de danger ?', dire: 'Encore ! Le pouce vert : pas de danger. La main rouge : danger.', savoir: 'Bien vu ! Ce qui brûle, ce qui coupe, ce qui empoisonne : danger.' },
      { t: 'tri', n: 6, bacs: BACS_DANGER, items: DANGER, txt: 'Les derniers ! Danger, ou pas de danger ?', dire: 'Les derniers ! Le pouce vert, ou la main rouge ?', savoir: 'Tu as l’œil d’un vrai pompier !' },
      { t: 'choix', img: 'allumettes', txt: 'Tu trouves quelque chose de dangereux. Que fais-tu ?',
        options: [{ img: 'appeler', mot: 'J’appelle un adulte', ok: 1 }, { img: 'toucher', mot: 'Je le prends', aide: 'Non, on ne touche pas ce qui est dangereux. On appelle un adulte.' }],
        savoir: 'Je ne touche pas, et j’appelle un adulte.' }
    ]
  });

  var BRULE = [
    { img: 'four', mot: 'Le four', bac: 'brule', aide: 'Le four est très chaud : ça brûle.' },
    { img: 'bougie', mot: 'La bougie', bac: 'brule', aide: 'La flamme de la bougie : ça brûle.' },
    { img: 'fer', mot: 'Le fer à repasser', bac: 'brule', aide: 'Le fer à repasser est très chaud : ça brûle.' },
    { img: 'casserole', mot: 'La casserole', bac: 'brule', aide: 'La casserole sur le feu : ça brûle.' },
    { img: 'bouilloire', mot: 'La bouilloire', bac: 'brule', aide: 'L’eau très chaude de la bouilloire : ça brûle.' },
    { img: 'barbecue', mot: 'Le barbecue', bac: 'brule', aide: 'Le barbecue est plein de braises : ça brûle.' },
    { img: 'couteau', mot: 'Le couteau', bac: 'coupe', aide: 'La lame du couteau : ça coupe.' },
    { img: 'ciseaux', mot: 'Les ciseaux', bac: 'coupe', aide: 'Les ciseaux : ça coupe.' },
    { img: 'verreCasse', mot: 'Le verre cassé', bac: 'coupe', aide: 'Les morceaux de verre : ça coupe.' },
    { img: 'scie', mot: 'La scie', bac: 'coupe', aide: 'Les dents de la scie : ça coupe.' },
    { img: 'rasoir', mot: 'Le rasoir', bac: 'coupe', aide: 'La lame du rasoir : ça coupe.' },
    { img: 'aiguille', mot: 'L’aiguille', bac: 'pique', aide: 'La pointe de l’aiguille : ça pique.' },
    { img: 'cactus', mot: 'Le cactus', bac: 'pique', aide: 'Les épines du cactus : ça pique.' },
    { img: 'punaise', mot: 'La punaise', bac: 'pique', aide: 'La pointe de la punaise : ça pique.' },
    { img: 'rose', mot: 'La rose', bac: 'pique', aide: 'Les épines de la rose : ça pique.' },
    { img: 'abeille', mot: 'L’abeille', bac: 'pique', aide: 'Le dard de l’abeille : ça pique.' }
  ];
  var BACS_BRULE = [{ id: 'brule', mot: 'Ça brûle', img: 'flamme' }, { id: 'coupe', mot: 'Ça coupe', img: 'couteau' }, { id: 'pique', mot: 'Ça pique', img: 'epine' }];
  M.MISSIONS[4].push({
    id: 'brule', nom: 'Brûle, coupe, pique', ico: 'flamme', teinte: '#ffe3c2',
    retenir: 'Ça brûle, ça coupe, ça pique : je regarde avec les yeux, pas avec les mains.',
    manches: [
      { t: 'tri', n: 4, bacs: BACS_BRULE, items: BRULE, txt: 'Ça brûle, ça coupe, ou ça pique ?',
        dire: 'Aïe ! Est-ce que ça brûle, comme la flamme ? Est-ce que ça coupe, comme le couteau ? Ou est-ce que ça pique ?', savoir: 'Bravo ! Tu sais pourquoi on n’y touche pas.' },
      { t: 'tri', n: 4, bacs: BACS_BRULE, items: BRULE, txt: 'Encore ! Ça brûle, ça coupe, ou ça pique ?', savoir: 'Bien vu ! On regarde avec les yeux, pas avec les mains.' },
      { t: 'tri', n: 5, bacs: BACS_BRULE, items: BRULE, txt: 'Les derniers ! Ça brûle, ça coupe, ou ça pique ?', savoir: 'Tu es très fort ! Ce qui fait mal, on le laisse aux adultes.' }
    ]
  });

  M.MISSIONS[4].push({
    id: 'ranger', nom: 'La maison rangée', ico: 'placard', teinte: '#dff0d0',
    retenir: 'Ce qui est dangereux se range tout en haut. C’est le travail des adultes : moi, je préviens.',
    manches: ['cuisine', 'sdb', 'salon', 'chambre'].map(function (p, i) {
      var nom = M.PIECES[p].nom;
      return { t: 'piece', piece: p, mode: 'ranger', txt: 'Dans ' + nom + ', montre ce qui est dangereux.',
        dire: (i ? '' : 'La maison est en désordre ! ') + 'Dans ' + nom + ', montre à Pimpon tout ce qui est dangereux. Il le range tout en haut.',
        savoir: ['Bravo ! La cuisine est sûre. Ce qui est dangereux se range tout en haut.', 'La salle de bain est sûre ! Les médicaments restent dans leur armoire fermée.',
          'Le salon est sûr ! Le feu, c’est l’affaire des adultes.', 'La chambre est sûre. Toute la maison est rangée, bravo !'][i] };
    })
  });

  var TENUE = [
    { id: 'pantalon', img: 'pantalon', mot: 'Le pantalon', indice: 'D’abord le pantalon !' },
    { id: 'bottes', img: 'bottes', mot: 'Les bottes', indice: 'Après le pantalon, les bottes !' },
    { id: 'veste', img: 'veste', mot: 'La veste', indice: 'Maintenant la veste !' },
    { id: 'casque', img: 'casque', mot: 'Le casque', indice: 'Maintenant le casque, sur la tête !' },
    { id: 'gants', img: 'gants', mot: 'Les gants', indice: 'Les gants, c’est tout à la fin !' }
  ];
  M.TENUE = TENUE;
  M.MISSIONS[4].push({
    id: 'habille', nom: 'Habille le pompier', ico: 'casque', teinte: '#d9e6ff',
    retenir: 'La tenue du pompier le protège du chaud : pantalon, bottes, veste, casque et gants.',
    manches: [
      { t: 'ordre', habille: 1, etapes: TENUE.slice(0, 3), txt: 'Alerte ! Habille Pimpon : le pantalon, les bottes, puis la veste.',
        dire: 'Alerte ! Pimpon doit s’habiller vite. D’abord le pantalon. Ensuite les bottes. Et puis la veste.', savoir: 'Bien ! Le pantalon, les bottes, la veste.' },
      { t: 'choix', img: 'casque', txt: 'À quoi sert le casque du pompier ?',
        options: [{ img: 'enfant', mot: 'À protéger la tête', ok: 1 }, { img: 'gateau', mot: 'À faire joli', aide: 'Il est beau, mais surtout il protège la tête.' }], savoir: 'Le casque protège la tête du pompier.' },
      { t: 'ordre', habille: 1, etapes: TENUE.slice(0, 4), txt: 'Encore une alerte ! Pantalon, bottes, veste, et le casque.',
        dire: 'Encore une alerte ! Le pantalon, les bottes, la veste, et puis le casque sur la tête.', savoir: 'Bravo ! Avec le casque, la tête est protégée.' },
      { t: 'ordre', habille: 1, etapes: TENUE, txt: 'Tout seul ! Pantalon, bottes, veste, casque, et les gants à la fin.',
        dire: 'À toi tout seul ! Le pantalon, les bottes, la veste, le casque, et les gants tout à la fin.', savoir: 'Pimpon est prêt ! Sa tenue le protège du chaud.' }
    ]
  });

  M.SONS = { pinpon: 'Pin-pon ! Pin-pon !', sonnette: 'Dring ! Dring !', cuicui: 'Cui-cui ! Cui-cui !', telephone: 'Tûûût… Tûûût…' };
  M.MISSIONS[4].push({
    id: 'sirene', nom: 'Pin-pon !', ico: 'camion', teinte: '#ffd9d2',
    retenir: 'Pin-pon ! Quand la sirène arrive, on laisse passer les pompiers.',
    manches: [
      { t: 'choix', txt: 'Montre le camion des pompiers.', options: [{ img: 'camion', mot: 'Le camion rouge', ok: 1 }, { img: 'bus', mot: 'Le bus', aide: 'Ça, c’est le bus. Le camion des pompiers est rouge.' }, { img: 'tracteur', mot: 'Le tracteur', aide: 'Ça, c’est le tracteur. Le camion des pompiers est rouge.' }],
        savoir: 'Le camion des pompiers est rouge, avec une échelle et une lumière bleue.' },
      { t: 'choix', son: 'pinpon', txt: 'Écoute bien. Qui fait ce bruit ?', options: [{ img: 'camion', mot: 'Les pompiers', ok: 1 }, { img: 'velo', mot: 'Le vélo', aide: 'Écoute encore : pin-pon, pin-pon ! C’est la sirène des pompiers.' }, { img: 'oiseau', mot: 'L’oiseau', aide: 'Écoute encore : pin-pon, pin-pon ! C’est la sirène des pompiers.' }],
        savoir: 'Pin-pon ! C’est la sirène des pompiers.' },
      { t: 'choix', txt: 'Montre l’ambulance. Elle emmène les malades à l’hôpital.', options: [{ img: 'ambulance', mot: 'L’ambulance', ok: 1 }, { img: 'tracteur', mot: 'Le tracteur', aide: 'Ça, c’est le tracteur. L’ambulance est blanche, avec une croix bleue.' }, { img: 'velo', mot: 'Le vélo', aide: 'Ça, c’est le vélo. L’ambulance est blanche, avec une croix bleue.' }],
        savoir: 'L’ambulance est blanche. Elle roule vite vers l’hôpital.' },
      { t: 'choix', son: 'sonnette', txt: 'Et ce bruit-là, qui le fait ?', options: [{ img: 'velo', mot: 'Le vélo', ok: 1 }, { img: 'camion', mot: 'Les pompiers', aide: 'Écoute encore : dring, dring ! C’est la sonnette du vélo.' }, { img: 'oiseau', mot: 'L’oiseau', aide: 'Écoute encore : dring, dring ! C’est la sonnette du vélo.' }],
        savoir: 'Dring ! C’est la sonnette du vélo. Ce n’est pas une sirène.' },
      { t: 'choix', txt: 'Montre la voiture de police.', options: [{ img: 'police', mot: 'La police', ok: 1 }, { img: 'ambulance', mot: 'L’ambulance', aide: 'Ça, c’est l’ambulance. La voiture de police a une bande bleue.' }, { img: 'bus', mot: 'Le bus', aide: 'Ça, c’est le bus. La voiture de police a une bande bleue.' }],
        savoir: 'Pompiers, ambulance, police : ils ont tous une lumière bleue et une sirène.' },
      { t: 'choix', son: 'cuicui', txt: 'Et celui-là ? Est-ce une sirène ?', options: [{ img: 'oiseau', mot: 'L’oiseau', ok: 1 }, { img: 'camion', mot: 'Les pompiers', aide: 'Écoute encore : cui-cui ! C’est l’oiseau qui chante.' }, { img: 'ambulance', mot: 'L’ambulance', aide: 'Écoute encore : cui-cui ! C’est l’oiseau qui chante.' }],
        savoir: 'Cui-cui, c’est l’oiseau. Quand on entend une vraie sirène, on laisse passer les secours.' }
    ]
  });

  function appel(img, txt, bon, mauvais, savoir) {
    return { t: 'choix', img: img, txt: txt, options: [{ img: 'appeler', mot: bon, ok: 1 }].concat(mauvais.map(function (m) { return { img: m[0], mot: m[1], aide: m[2] }; })), savoir: savoir };
  }
  M.MISSIONS[4].push({
    id: 'adulte', nom: 'J’appelle un adulte', ico: 'appeler', teinte: '#fff0b8',
    retenir: 'Un danger ? Je ne touche pas, je ne me cache pas : j’appelle très fort un adulte.',
    manches: [
      appel('allumettes', 'Tu trouves des allumettes par terre. Que fais-tu ?', 'J’appelle un adulte', [['toucher', 'Je joue avec', 'Non, les allumettes peuvent mettre le feu. On n’y touche pas : on appelle un adulte.']], 'Je n’y touche pas, et j’appelle un adulte.'),
      appel('fumee', 'Ça sent la fumée dans la maison. Que fais-tu ?', 'J’appelle très fort un adulte', [['cacher', 'Je me cache sous mon lit', 'On ne se cache jamais : les grands doivent te trouver tout de suite. On appelle très fort un adulte.']], 'De la fumée ? J’appelle très fort un adulte, et on sort ensemble. Je ne me cache jamais.'),
      appel('verreCasse', 'Un verre est tombé. Il est cassé. Que fais-tu ?', 'Je ne bouge pas, j’appelle un adulte', [['toucher', 'Je ramasse les morceaux', 'Non, le verre cassé coupe. On ne touche pas : on appelle un adulte.']], 'Le verre cassé coupe. C’est un adulte qui le ramasse.'),
      appel('medicaments', 'Tu trouves des pilules. On dirait des bonbons. Que fais-tu ?', 'Je n’y touche pas, j’appelle un adulte', [['gouter', 'Je les goûte', 'Surtout pas ! Ce ne sont pas des bonbons. On n’y goûte pas : on appelle un adulte.']], 'Les médicaments ne sont pas des bonbons. C’est un adulte qui les donne.'),
      appel('casserole', 'La casserole fume très fort, et tu es seul dans la cuisine. Que fais-tu ?', 'J’appelle très fort un adulte', [['toucher', 'Je prends la casserole', 'Non, la casserole brûle. On n’y touche pas : on appelle très fort un adulte.'], ['cacher', 'Je me cache', 'On ne se cache jamais. On appelle très fort un adulte.']], 'Je ne touche à rien, je m’éloigne, et j’appelle très fort un adulte.'),
      appel('detecteur', 'Bip, bip, bip ! Le détecteur de fumée sonne très fort. Que fais-tu ?', 'Je vais vite voir un adulte', [['cacher', 'Je me cache sous la couette', 'On ne se cache jamais quand ça sonne. On va vite voir un adulte.'], ['cubes', 'Je continue à jouer', 'Non, ce bruit dit : attention ! On va vite voir un adulte.']], 'Quand le détecteur sonne, je vais tout de suite voir un adulte, et on sort ensemble.')
    ]
  });

  M.MISSIONS[4].push({
    id: 'lance', nom: 'La lance à eau', ico: 'lance', teinte: '#d3ecfb',
    retenir: 'Ce sont les pompiers qui éteignent le feu. Moi, je sors et j’appelle un adulte.',
    manches: [
      { t: 'lance', cibles: 3, txt: 'À l’entraînement ! Arrose les flammes en carton.', dire: 'C’est l’entraînement des pompiers ! Pose ton doigt sur les flammes en carton, et arrose-les jusqu’à ce qu’elles disparaissent.', savoir: 'Bien visé ! Les pompiers arrosent le bas des flammes.' },
      { t: 'lance', cibles: 4, bouge: 1, txt: 'Attention, elles bougent ! Arrose-les toutes.', savoir: 'Bravo ! Tu vises comme un vrai pompier.' },
      { t: 'lance', cibles: 5, bouge: 1, txt: 'Les dernières ! Arrose les cinq flammes.', savoir: 'Tout est éteint ! À la maison, on n’éteint jamais un feu tout seul : on sort et on appelle un adulte.' }
    ]
  });

  M.MISSIONS[4].push({
    id: 'chat', nom: 'Sauve le chat', ico: 'chat', teinte: '#dff0d0',
    retenir: 'Un animal coincé en hauteur ? On ne grimpe pas : on demande à un adulte.',
    manches: [
      { t: 'echelle', arbres: 1, chats: 1, txt: 'Le chat est coincé ! Monte la grande échelle jusqu’à lui.', dire: 'Miaou ! Le chat est coincé dans l’arbre. Appuie sur la flèche pour monter la grande échelle jusqu’à lui.', savoir: 'Miaou, merci ! La grande échelle monte très haut.' },
      { t: 'echelle', arbres: 3, chats: 1, txt: 'Dans quel arbre est le chat ? Avance le camion, puis monte l’échelle.', dire: 'Oh ! Dans quel arbre est le chat ? Touche cet arbre : le camion avance. Puis appuie sur la flèche du haut pour monter l’échelle.', savoir: 'Sauvé ! Le camion se gare juste sous l’arbre.' },
      { t: 'echelle', arbres: 3, chats: 2, txt: 'Deux chats sont coincés ! Sauve-les tous les deux.', savoir: 'Les deux chats sont sauvés ! Toi, ne grimpe jamais tout seul : demande à un adulte.' }
    ]
  });

  /* ═════════════════════════ 7 ANS ═════════════════════════ */
  M.MISSIONS[7].push({
    id: 'pictos', nom: 'Les pictogrammes', ico: 'clp_inflammable', teinte: '#ffd9d2',
    retenir: 'Un losange rouge sur un produit veut dire : danger. Je n’y touche pas et je préviens un adulte.',
    manches: [
      { gen: 'picto', sens: 'mot' }, { gen: 'picto', sens: 'mot' }, { gen: 'picto', sens: 'img' }, { gen: 'picto', sens: 'mot' }, { gen: 'picto', sens: 'img' },
      { t: 'choix', img: 'produit', txt: 'Sous l’évier, tu trouves une bouteille avec un losange rouge. Que fais-tu ?', options: [
        { mot: 'Je n’y touche pas et je préviens un adulte', ok: 1 },
        { mot: 'Je la sens pour savoir ce que c’est', aide: 'Respirer un produit peut être dangereux. On n’ouvre pas, on ne sent pas : on prévient un adulte.' },
        { mot: 'Je la verse dans une bouteille d’eau vide', aide: 'Jamais : quelqu’un pourrait la boire par erreur. Un produit reste dans sa bouteille d’origine.' }],
        savoir: 'Un losange rouge : je n’y touche pas. Et un produit ne change jamais de bouteille.' },
      { t: 'choix', img: 'placard', txt: 'Où range-t-on les produits dangereux ?', options: [
        { mot: 'En hauteur, dans un placard fermé à clé', ok: 1 },
        { mot: 'Par terre, sous l’évier ouvert', aide: 'Trop facile à attraper pour un petit. Il faut un endroit en hauteur et fermé.' },
        { mot: 'Au frigo, à côté du jus de fruits', aide: 'Surtout pas : on pourrait le confondre avec une boisson.' }],
        savoir: 'En hauteur et sous clé, dans leur emballage d’origine, loin de ce qui se mange.' }
    ]
  });

  var BACS_NUM = [{ id: '15', mot: 'SAMU', gros: '15' }, { id: '17', mot: 'Police', gros: '17' }, { id: '18', mot: 'Pompiers', gros: '18' }, { id: '112', mot: 'Europe', gros: '112' }];
  var E112 = 'Oui, le 112 marche toujours, partout en Europe. Le numéro direct, c’est le ';
  var SITUATIONS = [
    { img: 'fumee', mot: 'Une fumée noire sort de la fenêtre des voisins.', bac: '18', aussi: { '112': E112 + '18 : les pompiers.' }, aide: 'Un incendie : ce sont les pompiers, le 18. Le 112 marche aussi.' },
    { img: 'ambulance', mot: 'Ta grand-mère fait un malaise et ne répond plus.', bac: '15', aussi: { '112': E112 + '15 : le SAMU.', '18': 'Oui, les pompiers viennent aussi : les secours se passent l’appel. Le numéro direct, c’est le 15, le SAMU.' }, aide: 'Une urgence médicale : c’est le SAMU, le 15. Le 18 et le 112 marchent aussi.' },
    { img: 'police', mot: 'Quelqu’un casse la vitre d’une voiture pour la voler.', bac: '17', aussi: { '112': E112 + '17 : la police.' }, aide: 'Un vol, une personne menaçante : c’est la police ou la gendarmerie, le 17.' },
    { img: 'voiturette', mot: 'Un accident de voiture : des personnes sont blessées.', bac: '18', aussi: { '112': E112 + '18 : les pompiers.', '15': 'Oui, le SAMU vient aussi : les secours se passent l’appel. Pour un accident, on pense d’abord aux pompiers, le 18.', '17': 'Oui, la police vient aussi sur les accidents. Mais pour des blessés, on pense d’abord aux pompiers, le 18.' }, aide: 'Un accident avec des blessés : les pompiers, le 18. Le 15, le 17 et le 112 marchent aussi.' },
    { img: 'europe', mot: 'En vacances en Italie, tu vois un accident.', bac: '112', aide: 'À l’étranger, un seul numéro marche dans toute l’Europe : le 112.' },
    { img: 'ballon', mot: 'Ton ballon est tombé dans le jardin du voisin.', bac: 'aucun', aide: 'Personne n’est en danger : on n’appelle pas les secours. On demande à un adulte.' },
    { img: 'four', mot: 'Une forte odeur de gaz dans l’immeuble.', bac: '18', aussi: { '112': E112 + '18 : les pompiers.' }, aide: 'Une fuite de gaz : on sort sans toucher à la lumière ni à la sonnette, et on appelle le 18 une fois dehors.' },
    { img: 'porte', mot: 'Un inconnu essaie de forcer la porte de la maison.', bac: '17', aussi: { '112': E112 + '17 : la police.' }, aide: 'Quelqu’un de menaçant : c’est la police ou la gendarmerie, le 17.' },
    { img: 'produit', mot: 'Ton petit frère a avalé un produit ménager.', bac: '15', aussi: { '112': E112 + '15 : le SAMU.', '18': 'Oui, les pompiers répondent aussi. Le numéro direct, c’est le 15, le SAMU.' }, aide: 'Un empoisonnement : c’est le SAMU, le 15. On ne fait ni boire ni vomir.' },
    { img: 'gateau', mot: 'Tu t’ennuies et tu as envie de faire une blague.', bac: 'aucun', aide: 'Jamais : pendant une blague, une personne vraiment en danger attend au bout du fil.' },
    { img: 'eau', mot: 'Une personne est tombée dans la rivière.', bac: '18', aussi: { '112': E112 + '18 : les pompiers.' }, aide: 'Une personne en danger : les pompiers, le 18. On ne saute pas à l’eau soi-même.' },
    { img: 'chat', mot: 'Ton chat dort sur le canapé et ne veut pas bouger.', bac: 'aucun', aide: 'Ce n’est pas une urgence : personne n’est en danger. On n’appelle pas.' }
  ];
  var BACS_SITU = BACS_NUM.concat([{ id: 'aucun', mot: 'Pas d’appel', img: 'non' }]);
  M.MISSIONS[7].push({
    id: 'numeros', nom: 'Quel numéro ?', ico: 'telephone', teinte: '#d6f3ee',
    retenir: '15 : le SAMU. 17 : la police. 18 : les pompiers. 112 : partout en Europe. Gratuits, pour les vraies urgences.',
    manches: [
      { t: 'tri', n: 4, bacs: BACS_NUM, txt: 'Quel numéro appelle qui ?', items: [
        { img: 'ambulance', mot: 'Le SAMU : les médecins des urgences', bac: '15', aide: 'Le SAMU, pour les urgences médicales, c’est le 15.' },
        { img: 'police', mot: 'La police ou la gendarmerie', bac: '17', aide: 'La police et la gendarmerie, c’est le 17.' },
        { img: 'camion', mot: 'Les pompiers', bac: '18', aide: 'Les pompiers, c’est le 18.' },
        { img: 'europe', mot: 'Le numéro d’urgence de toute l’Europe', bac: '112', aide: 'Le numéro d’urgence européen, c’est le 112.' }],
        savoir: '15 : le SAMU. 17 : la police. 18 : les pompiers. 112 : partout en Europe.' },
      { t: 'tri', n: 4, bacs: BACS_SITU, items: SITUATIONS, txt: 'Aucun adulte n’est là. Quel numéro composes-tu ?', savoir: 'S’il y a un adulte, on le prévient d’abord. Sinon, on appelle le bon numéro.' },
      { t: 'tri', n: 4, bacs: BACS_SITU, items: SITUATIONS, txt: 'Encore ! Aucun adulte n’est là. Quel numéro ?', savoir: 'En cas de doute, le 112 répond toujours et prévient le bon service.' },
      { t: 'choix', img: 'telephone', txt: 'Appeler le 15, le 17, le 18 ou le 112, est-ce payant ?', options: [
        { mot: 'Non, c’est gratuit, même sans crédit', ok: 1 },
        { mot: 'Oui, c’est très cher', aide: 'Non : les numéros d’urgence sont gratuits, avec un téléphone fixe ou un portable.' },
        { mot: 'Ça dépend de l’heure', aide: 'Non : ils sont gratuits, jour et nuit.' }],
        savoir: 'Les numéros d’urgence sont gratuits, jour et nuit.' },
      { t: 'choix', img: 'telephone', txt: 'Une personne sourde a besoin de secours. Que peut-elle faire ?', options: [
        { mot: 'Écrire un SMS au 114', ok: 1 },
        { mot: 'Attendre que quelqu’un passe', aide: 'Elle peut agir seule : un numéro est fait pour cela, et on lui écrit.' },
        { mot: 'Crier dans le téléphone', aide: 'Elle n’entendrait pas la réponse. Il existe un numéro à qui l’on écrit.' }],
        savoir: 'Le 114 se contacte par écrit ou en vidéo, jour et nuit. Il est gratuit, pour les personnes sourdes ou qui entendent mal.' },
      { t: 'choix', img: 'telephone', txt: 'Tu as composé le 18 par erreur, et quelqu’un répond. Que fais-tu ?', options: [
        { mot: 'Je reste en ligne et j’explique mon erreur', ok: 1 },
        { mot: 'Je raccroche vite sans rien dire', aide: 'Si tu raccroches, les secours peuvent croire que tu es en danger. On explique simplement l’erreur.' },
        { mot: 'J’invente une histoire', aide: 'Jamais : les secours partiraient pour rien, alors que quelqu’un a vraiment besoin d’eux.' }],
        savoir: 'On ne raccroche pas : on dit simplement « Je me suis trompé, tout va bien. »' }
    ]
  });

  M.MISSIONS[7].push({
    id: 'allo', nom: 'Allô, les secours ?', ico: 'bulle', teinte: '#e3dcff',
    retenir: 'Au téléphone : qui je suis, où je suis, ce qui se passe. Je réponds aux questions et je ne raccroche pas le premier.',
    manches: [
      { t: 'ordre', img: 'telephone', txt: 'Tu appelles les pompiers. Retiens : qui, où, quoi. Remets les phrases dans cet ordre.', etapes: [
        { mot: 'Qui je suis : « Je m’appelle Léa. »' }, { mot: 'Où je suis : « 3 rue des Lilas, à Nantes. »' }, { mot: 'Ce qui se passe : « La poubelle brûle. »' }],
        savoir: 'Qui, où, quoi : avec ces trois réponses, les secours savent où aller et quoi apporter.' },
      { t: 'choix', img: 'maison', txt: 'Les secours demandent où tu es, mais tu ne connais pas l’adresse. Que dis-tu ?', options: [
        { mot: 'Ce que je vois : le nom d’un magasin, d’une école', ok: 1 },
        { mot: '« Je ne sais pas », et je raccroche', aide: 'On ne raccroche pas. On décrit ce qu’on voit autour de soi : un magasin, une école, un panneau.' },
        { mot: 'J’invente une adresse', aide: 'Avec une fausse adresse, les secours iraient au mauvais endroit. On décrit ce qu’on voit.' }],
        savoir: 'Un magasin, une école, un panneau de rue : tout ce qu’on voit aide les secours à nous trouver. Et si tu apprenais ton adresse ?' },
      { t: 'ordre', img: 'telephone', txt: 'De la fumée sort du garage. Sami appelle le 18. Qui, où, quoi : remets son appel en ordre.', etapes: [
        { mot: '« Allô ? Je m’appelle Sami. »' }, { mot: '« Je suis au 8 rue du Port, à Brest. »' }, { mot: '« De la fumée sort du garage. »' }, { mot: 'Je réponds aux questions.' }],
        savoir: 'Après « qui, où, quoi », le pompier pose des questions : on y répond calmement.' },
      { t: 'tri', n: 5, txt: 'Au téléphone avec les secours, est-ce utile de le dire ?', bacs: [{ id: 'oui', mot: 'Utile', img: 'oui' }, { id: 'non', mot: 'Inutile', img: 'non' }], items: [
        { mot: 'Mon nom', bac: 'oui', aide: 'Utile : on commence par dire qui on est.' },
        { mot: 'L’adresse, l’étage, le code de la porte', bac: 'oui', aide: 'Très utile : c’est ce qui permet aux secours d’arriver au bon endroit.' },
        { mot: 'Ce qui se passe', bac: 'oui', aide: 'Utile : les secours doivent savoir quoi apporter.' },
        { mot: 'Combien de personnes sont en danger', bac: 'oui', aide: 'Utile : les secours envoient plus ou moins de monde.' },
        { mot: 'Le numéro de téléphone d’où j’appelle', bac: 'oui', aide: 'Utile : les secours peuvent rappeler si la ligne coupe.' },
        { mot: 'Mon dessin animé préféré', bac: 'non', aide: 'Inutile : pendant ce temps, les secours ne partent pas.' },
        { mot: 'La couleur de mes chaussettes', bac: 'non', aide: 'Inutile : ça n’aide pas les secours.' },
        { mot: 'Ce que j’ai mangé à midi', bac: 'non', aide: 'Inutile : ça n’aide pas les secours.' }],
        savoir: 'On dit l’essentiel, clairement : qui, où, quoi, combien de personnes.' },
      { t: 'ordre', img: 'telephone', txt: 'Un appel complet au 18, du début à la fin. Qui, où, quoi, et ensuite ?', etapes: [
        { mot: 'Je dis mon nom.' }, { mot: 'Je dis où je suis.' }, { mot: 'Je dis ce qui se passe.' }, { mot: 'Je réponds aux questions.' }, { mot: 'Je raccroche quand on me le dit.' }],
        savoir: 'On ne raccroche jamais le premier : le pompier a peut-être encore un conseil à donner.' }
    ]
  });

  var BACS_VF = [{ id: 'oui', mot: 'À faire', img: 'oui' }, { id: 'non', mot: 'À ne pas faire', img: 'non' }];
  function cote(img, txt, bon, savoir) {
    var noms = { air: 'L’air', chaleur: 'La chaleur', combustible: 'Le combustible' };
    return { t: 'choix', img: 'triangle', apres: 'triangle_' + bon, txt: txt, savoir: savoir, options: ['air', 'chaleur', 'combustible'].map(function (c) {
      return c === bon ? { mot: noms[c], ok: 1 } : { mot: noms[c], aide: 'Pas ce côté-là. Cherche ce qui manque au feu après ce geste.' };
    }) };
  }
  M.MISSIONS[7].push({
    id: 'triangle', nom: 'Le triangle du feu', ico: 'triangle', teinte: '#ffe3c2',
    retenir: 'Un feu a besoin de trois choses : un combustible, de l’air et de la chaleur. Si on en enlève une, il s’éteint.',
    manches: [
      { t: 'tri', n: 6, txt: 'Pour faire du feu, il faut trois choses. Lesquelles ?', bacs: [{ id: 'oui', mot: 'Il en faut', img: 'oui' }, { id: 'non', mot: 'Pas besoin', img: 'non' }], items: [
        { img: 'bois', mot: 'Un combustible : du bois, du papier…', bac: 'oui', aide: 'Il en faut : le combustible, c’est ce qui brûle.' },
        { img: 'triangle', mot: 'De l’air', bac: 'oui', aide: 'Il en faut : sans l’oxygène de l’air, pas de flamme.' },
        { img: 'allumettes', mot: 'De la chaleur : une étincelle, une flamme', bac: 'oui', aide: 'Il en faut : c’est la chaleur qui allume le feu.' },
        { img: 'eau', mot: 'De l’eau', bac: 'non', aide: 'Pas besoin : l’eau refroidit, elle éteint le feu.' },
        { img: 'sable', mot: 'Du sable', bac: 'non', aide: 'Pas besoin : le sable ne brûle pas, il étouffe le feu.' },
        { img: 'glacon', mot: 'De la glace', bac: 'non', aide: 'Pas besoin : la glace refroidit.' }],
        savoir: 'Combustible, air, chaleur : ce sont les trois côtés du triangle du feu.' },
      { t: 'tri', n: 6, txt: 'Est-ce un combustible ? Est-ce que ça brûle ?', bacs: [{ id: 'oui', mot: 'Ça brûle', img: 'flamme' }, { id: 'non', mot: 'Ça ne brûle pas', img: 'non' }], items: [
        { img: 'bois', mot: 'Le bois', bac: 'oui', aide: 'Le bois brûle : c’est un combustible.' },
        { img: 'papier', mot: 'Le papier', bac: 'oui', aide: 'Le papier brûle très vite : c’est un combustible.' },
        { img: 'tissu', mot: 'Le tissu', bac: 'oui', aide: 'Le tissu brûle : rideaux et vêtements restent loin des flammes.' },
        { img: 'essence', mot: 'L’essence', bac: 'oui', aide: 'L’essence brûle très facilement : c’est un combustible.' },
        { img: 'pierre', mot: 'La pierre', bac: 'non', aide: 'La pierre ne brûle pas.' },
        { img: 'eau', mot: 'L’eau', bac: 'non', aide: 'L’eau ne brûle pas : elle éteint.' },
        { img: 'sable', mot: 'Le sable', bac: 'non', aide: 'Le sable ne brûle pas.' },
        { img: 'cle', mot: 'La clé en métal', bac: 'non', aide: 'Le métal de la clé ne brûle pas, mais il peut devenir brûlant.' }],
        savoir: 'Bois, papier, tissu, essence : tout ce qui brûle reste loin des flammes et de la chaleur.' },
      cote('bougie', 'Un adulte retourne un verre sur une petite bougie : elle s’éteint. Quel côté a-t-il enlevé ?', 'air', 'Sous le verre, l’air ne se renouvelle plus : bientôt, il n’y a plus assez d’oxygène, et la flamme s’éteint.'),
      cote('lance', 'Les pompiers arrosent le feu avec beaucoup d’eau. Quel côté du triangle enlèvent-ils ?', 'chaleur', 'L’eau refroidit ce qui brûle : sans chaleur, le feu s’arrête.'),
      cote('bois', 'En forêt, les pompiers coupent les arbres devant le feu pour faire un chemin vide. Quel côté enlèvent-ils ?', 'combustible', 'Arrivé au chemin vide, le feu n’a presque plus rien à brûler : les pompiers peuvent l’arrêter.'),
      { t: 'choix', img: 'casserole', txt: 'L’huile d’une poêle prend feu. Que fait l’adulte ?', options: [
        { mot: 'Il éteint la plaque et pose un couvercle', ok: 1 },
        { mot: 'Il jette de l’eau dessus', aide: 'Surtout pas : de l’eau sur de l’huile en feu fait jaillir de grandes flammes.' },
        { mot: 'Il porte la poêle dehors', aide: 'On ne déplace pas une poêle en feu : on pourrait se brûler et mettre le feu ailleurs.' }],
        savoir: 'Jamais d’eau sur de l’huile en feu. Un couvercle enlève l’air : le feu s’étouffe.' },
      { t: 'choix', img: 'flamme', txt: 'Et toi, si tu vois un début de feu, que fais-tu ?', options: [
        { mot: 'Je m’éloigne et je préviens vite un adulte', ok: 1 },
        { mot: 'J’essaie de l’éteindre tout seul', aide: 'Non : un feu grandit très vite. On s’éloigne et on prévient un adulte.' },
        { mot: 'Je regarde ce qui va se passer', aide: 'Non : la fumée et le feu vont très vite. On s’éloigne tout de suite et on prévient.' }],
        savoir: 'Éteindre un feu, c’est le travail des adultes et des pompiers. Moi, je m’éloigne et je préviens.' }
    ]
  });

  M.MISSIONS[7].push({
    id: 'fumee', nom: 'Alerte fumée', ico: 'baisser', teinte: '#e4e7ea',
    retenir: 'Je sors baissé, je ferme les portes, je vais au point de rassemblement. Dehors, on appelle le 18 ou le 112.',
    manches: [
      { t: 'choix', img: 'fumee', txt: 'La fumée est chaude : elle monte. Où trouve-t-on l’air le plus frais ?', options: [
        { mot: 'Près du sol : je me baisse', ok: 1 },
        { mot: 'En hauteur : je monte sur une chaise', aide: 'Non : la fumée monte et s’accumule au plafond. L’air respirable est en bas.' },
        { mot: 'C’est partout pareil', aide: 'Non : la fumée chaude monte. L’air le plus frais est près du sol.' }],
        savoir: 'La fumée est le plus grand danger d’un incendie. On avance baissé, le nez près du sol.' },
      { t: 'choix', img: 'porte', txt: 'Un feu démarre dans la cuisine. Tout le monde sort. Et la porte de la cuisine ?', options: [
        { mot: 'On la ferme derrière soi', ok: 1 },
        { mot: 'On la laisse grande ouverte', aide: 'Une porte ouverte laisse passer la fumée et l’air qui nourrit le feu. On la ferme.' },
        { mot: 'On ouvre aussi les fenêtres', aide: 'L’air frais attise le feu. On ferme la porte et on sort.' }],
        savoir: 'Une porte fermée retient le feu et la fumée pendant plusieurs minutes.' },
      { t: 'ordre', img: 'sortir', txt: 'Le feu a pris dans le salon. Le chemin de la sortie est libre. Remets les bons gestes en ordre.', etapes: [
        { mot: 'Je crie « Au feu ! » pour prévenir.' }, { mot: 'Je sors vite, en me baissant.' }, { mot: 'Je vais au point de rassemblement.' }, { mot: 'Arrivés là, on appelle le 18 ou le 112.' }],
        savoir: 'On sort d’abord, on téléphone ensuite : dehors, à l’abri.' },
      { t: 'tri', n: 6, bacs: BACS_VF, txt: 'Pendant un incendie : à faire, ou à ne pas faire ?', items: [
        { img: 'cacher', mot: 'Me cacher sous le lit ou dans un placard', bac: 'non', aide: 'À ne pas faire : les pompiers ne te trouveraient pas. On sort, ou on se montre à la fenêtre.' },
        { img: 'ascenseur', mot: 'Prendre l’ascenseur', bac: 'non', aide: 'À ne pas faire : l’ascenseur peut se bloquer et se remplir de fumée.' },
        { img: 'doudou', mot: 'Retourner chercher mon doudou', bac: 'non', aide: 'À ne pas faire : on ne retourne jamais à l’intérieur. Les objets se remplacent, pas toi.' },
        { img: 'porte', mot: 'Fermer les portes derrière moi', bac: 'oui', aide: 'À faire : une porte fermée retient le feu et la fumée.' },
        { img: 'baisser', mot: 'Me baisser sous la fumée', bac: 'oui', aide: 'À faire : l’air respirable est près du sol.' },
        { img: 'rassemblement', mot: 'Attendre au point de rassemblement', bac: 'oui', aide: 'À faire : là, on voit tout de suite si quelqu’un manque.' },
        { img: 'escalier', mot: 'Descendre par l’escalier, s’il est sans fumée', bac: 'oui', aide: 'À faire : l’escalier sans fumée est le bon chemin. L’ascenseur, jamais.' },
        { img: 'porte', mot: 'Ouvrir une porte brûlante', bac: 'non', aide: 'À ne pas faire : si la porte est chaude, le feu est derrière. On reste dans la pièce et on se montre à la fenêtre.' }],
        savoir: 'Se baisser, sortir, fermer les portes, se retrouver dehors : et ne jamais se cacher.' },
      { t: 'choix', img: 'fenetre', txt: 'Le couloir est plein de fumée : impossible de sortir. Que fais-tu ?', options: [
        { mot: 'Je ferme la porte et je me montre à la fenêtre', ok: 1 },
        { mot: 'Je traverse la fumée en courant', aide: 'Jamais : on ne traverse pas la fumée, même en courant. On reste à l’abri derrière une porte fermée.' },
        { mot: 'Je me cache dans le placard', aide: 'Jamais : les pompiers doivent te voir. On ferme la porte et on se montre à la fenêtre.' }],
        savoir: 'Porte fermée, un linge mouillé en bas de la porte, et on se signale à la fenêtre : les pompiers viennent te chercher.' },
      { t: 'choix', img: 'rassemblement', txt: 'À quoi sert le point de rassemblement ?', options: [
        { mot: 'À vérifier que tout le monde est sorti', ok: 1 },
        { mot: 'À regarder le feu de plus près', aide: 'Non : il est loin du danger. On s’y retrouve pour se compter.' },
        { mot: 'À attendre avant de rentrer chercher ses affaires', aide: 'Non : on ne retourne jamais à l’intérieur. On s’y retrouve pour se compter.' }],
        savoir: 'Un arbre, un portail, la boîte aux lettres : en famille, on choisit à l’avance l’endroit où se retrouver.' },
      { t: 'choix', img: 'doudou', txt: 'Tout le monde est dehors. Tu as oublié ton jouet préféré dans ta chambre…', options: [
        { mot: 'Je reste dehors, avec les autres', ok: 1 },
        { mot: 'J’y retourne très vite', aide: 'Jamais : la fumée va plus vite que toi. On ne retourne pas à l’intérieur.' },
        { mot: 'J’envoie mon petit frère', aide: 'Jamais : personne ne retourne à l’intérieur, ni toi, ni les autres.' }],
        savoir: 'On ne retourne jamais dans une maison en feu. Seuls les pompiers y entrent, avec leur équipement.' }
    ]
  });

  M.MISSIONS[7].push({
    id: 'chasse', nom: 'Chasse aux dangers', ico: 'loupe', teinte: '#dff0d0',
    retenir: 'Dans chaque pièce, des dangers se cachent. Les repérer, c’est déjà les éviter.',
    manches: ['cuisine', 'sdb', 'garage', 'jardin'].map(function (p, i) {
      var nom = M.PIECES[p].nom;
      return { t: 'piece', piece: p, mode: 'chercher', txt: 'Cinq dangers se cachent dans ' + nom + '. Trouve-les !',
        savoir: ['La cuisine est l’une des pièces les plus dangereuses. Manches tournés, produits rangés : elle est sûre !', 'L’eau et l’électricité ne font pas bon ménage. La salle de bain est sûre !',
          'Au garage, outils et produits se rangent en hauteur, bien fermés.', 'Au jardin aussi, on ouvre l’œil : feu, eau, lames. Bravo, inspecteur !'][i] };
    })
  });

  M.MISSIONS[7].push({
    id: 'plan', nom: 'Le plan d’évacuation', ico: 'plan', teinte: '#d6f3ee',
    retenir: 'Je connais deux chemins pour sortir de chez moi, et notre point de rassemblement.',
    manches: [
      { t: 'plan', plan: 'maison', txt: 'Trace le chemin de ta chambre jusqu’au point de rassemblement, dans le jardin.', savoir: 'Voilà ton chemin d’évacuation. À la maison aussi, repère-le à l’avance.' },
      { t: 'plan', plan: 'fumee', txt: 'De la fumée dans le couloir ! Trouve un autre chemin vers le point de rassemblement.', savoir: 'On ne traverse jamais la fumée. C’est pour cela qu’il faut connaître deux sorties.' },
      { t: 'plan', plan: 'immeuble', txt: 'Dans l’immeuble : rejoins le point de rassemblement, dehors, en évitant la fumée.', savoir: 'En cas d’incendie, jamais l’ascenseur : on descend par l’escalier, s’il n’est pas enfumé.' },
      { t: 'plan', plan: 'grande', txt: 'Une grande maison, deux fumées. Quel chemin mène au point de rassemblement ?', savoir: 'Bravo ! Avec ta famille, dessine le plan de ta maison et choisis votre point de rassemblement.' }
    ]
  });

  M.MISSIONS[7].push({
    id: 'materiel', nom: 'Le camion', ico: 'grandeEchelle', teinte: '#ffd9d2',
    retenir: 'Lance, tuyaux, échelle, appareil respiratoire, radio : dans le camion, chaque outil a son rôle.',
    manches: [
      { gen: 'outil', sens: 'outil' }, { gen: 'outil', sens: 'usage' }, { gen: 'outil', sens: 'outil' }, { gen: 'outil', sens: 'usage' }, { gen: 'outil', sens: 'outil' },
      { t: 'tri', n: 6, txt: 'Est-ce que ça se range dans le camion des pompiers ?', bacs: [{ id: 'oui', mot: 'Dans le camion', img: 'camion' }, { id: 'non', mot: 'Pas dans le camion', img: 'non' }], items: [
        { img: 'lance', mot: 'La lance', bac: 'oui', aide: 'Dans le camion : la lance projette l’eau.' },
        { img: 'tuyau', mot: 'Les tuyaux', bac: 'oui', aide: 'Dans le camion : les tuyaux amènent l’eau.' },
        { img: 'hache', mot: 'La hache', bac: 'oui', aide: 'Dans le camion : elle sert à ouvrir un passage.' },
        { img: 'radio', mot: 'La radio', bac: 'oui', aide: 'Dans le camion : elle sert à se parler.' },
        { img: 'ari', mot: 'L’appareil respiratoire', bac: 'oui', aide: 'Dans le camion : il permet de respirer dans la fumée.' },
        { img: 'lampe', mot: 'La lampe', bac: 'oui', aide: 'Dans le camion : elle éclaire dans la fumée.' },
        { img: 'parapluie', mot: 'Le parapluie', bac: 'non', aide: 'Pas dans le camion : les pompiers n’ont pas peur de la pluie !' },
        { img: 'guitare', mot: 'La guitare', bac: 'non', aide: 'Pas dans le camion : la guitare reste à la caserne.' },
        { img: 'gateau', mot: 'Le gâteau', bac: 'non', aide: 'Pas dans le camion : le gâteau, c’est pour le retour à la caserne.' },
        { img: 'ballon', mot: 'Le ballon', bac: 'non', aide: 'Pas dans le camion : le ballon, c’est pour le sport à la caserne.' }],
        savoir: 'Chaque outil a sa place dans un coffre du camion : on le trouve les yeux fermés.' },
      { t: 'choix', img: 'veste', txt: 'Pourquoi la tenue des pompiers a-t-elle des bandes qui brillent ?', options: [
        { mot: 'Pour être vus dans le noir et la fumée', ok: 1 },
        { mot: 'Pour tenir chaud', aide: 'Non : les bandes renvoient la lumière. Elles servent à être vu.' },
        { mot: 'Pour faire joli', aide: 'Elles sont jolies, mais surtout elles renvoient la lumière : on voit le pompier de loin.' }],
        savoir: 'Les bandes renvoient la lumière des lampes et des phares : on repère les pompiers de loin.' }
    ]
  });

  M.MISSIONS[7].push({
    id: 'detecteur', nom: 'Le détecteur', ico: 'detecteur', teinte: '#fff0b8',
    retenir: 'Le détecteur de fumée veille même la nuit. Quand il sonne : on se lève, on sort, on appelle.',
    manches: [
      { t: 'choix', img: 'detecteur', txt: 'À quoi sert le détecteur de fumée ?', options: [
        { mot: 'À sonner très fort dès qu’il y a de la fumée', ok: 1 },
        { mot: 'À éteindre le feu tout seul', aide: 'Non : il ne fait que sonner. C’est déjà beaucoup : il réveille toute la maison.' },
        { mot: 'À appeler les pompiers tout seul', aide: 'Non : il ne fait que sonner. C’est à nous de sortir et d’appeler le 18.' }],
        savoir: 'La nuit, on ne sent pas la fumée en dormant. Le détecteur, lui, ne dort jamais.' },
      { t: 'choix', img: 'maison', txt: 'Où installe-t-on le détecteur de fumée ?', options: [
        { mot: 'Au plafond, dans le couloir des chambres', ok: 1 },
        { mot: 'Dans la cuisine, au-dessus des plaques', aide: 'La vapeur et les fumées de cuisson le feraient sonner pour rien.' },
        { mot: 'Dans la salle de bain', aide: 'La vapeur de la douche le ferait sonner pour rien.' }],
        savoir: 'Au plafond, car la fumée monte, et près des chambres, pour réveiller tout le monde.' },
      { t: 'choix', img: 'pile', txt: 'Il fait un petit « bip » de temps en temps. Que veut-il dire ?', options: [
        { mot: 'Sa pile est presque vide', ok: 1 },
        { mot: 'Il y a le feu', aide: 'Non : pour un feu, il sonne très fort et sans arrêt. Un petit bip, c’est la pile.' },
        { mot: 'Il est cassé, on peut l’enlever', aide: 'Non, on ne l’enlève pas : un petit bip, c’est la pile. On prévient un adulte pour la changer.' }],
        savoir: 'Un petit bip régulier : on prévient un adulte pour changer la pile. On ne la retire jamais sans la remplacer.' },
      { t: 'choix', img: 'detecteur', txt: 'Comment vérifie-t-on que le détecteur marche bien ?', options: [
        { mot: 'Un adulte appuie sur le bouton de test', ok: 1 },
        { mot: 'On allume une allumette dessous', aide: 'Surtout pas : on ne joue jamais avec le feu. Il y a un bouton de test.' },
        { mot: 'On attend qu’il y ait un vrai feu', aide: 'Ce serait trop tard. On le teste avec son bouton, une fois par mois.' }],
        savoir: 'Un test une fois par mois, et un coup de chiffon contre la poussière.' },
      { t: 'tri', n: 5, txt: 'Le détecteur de fumée : vrai ou faux ?', bacs: [{ id: 'oui', mot: 'Vrai', img: 'oui' }, { id: 'non', mot: 'Faux', img: 'non' }], items: [
        { mot: 'Il en faut au moins un dans chaque logement.', bac: 'oui', aide: 'Vrai : en France, c’est obligatoire dans tous les logements.' },
        { mot: 'On peut retirer la pile si le bip dérange.', bac: 'non', aide: 'Faux : sans pile, il ne protège plus personne. On la remplace.' },
        { mot: 'Il repère la fumée avant nous quand on dort.', bac: 'oui', aide: 'Vrai : en dormant, on ne sent pas la fumée.' },
        { mot: 'Il remplace les pompiers.', bac: 'non', aide: 'Faux : il prévient seulement. Il faut sortir et appeler le 18.' },
        { mot: 'On le fixe au plafond parce que la fumée monte.', bac: 'oui', aide: 'Vrai : la fumée chaude monte vers le plafond.' },
        { mot: 'Il ne sert que pendant la journée.', bac: 'non', aide: 'Faux : c’est surtout la nuit qu’il est précieux.' },
        { mot: 'On le teste une fois par mois.', bac: 'oui', aide: 'Vrai : avec le bouton de test.' }],
        savoir: 'Obligatoire dans chaque logement, il laisse le temps de sortir.' },
      { t: 'choix', img: 'detecteur', txt: 'En pleine nuit, l’alarme sonne très fort, sans s’arrêter. Que fais-tu ?', options: [
        { mot: 'Je me lève, je réveille ma famille, on sort', ok: 1 },
        { mot: 'Je me bouche les oreilles et je me rendors', aide: 'Non : cette alarme dit qu’il y a peut-être de la fumée. On se lève tout de suite.' },
        { mot: 'Je me cache sous la couette', aide: 'On ne se cache jamais. On se lève, on prévient et on sort.' }],
        savoir: 'Quand ça sonne : on se lève, on sort, et dehors on appelle le 18 ou le 112.' }
    ]
  });

  /* ───────── les manches tirées au sort ───────── */
  // un hasard qu'on peut rejouer : la même graine donne les mêmes défis
  M.alea = function (graine) { var a = (graine >>> 0) || 1; return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  M.melange = function (t, rnd) { var r = t.slice(), i, j, x; for (i = r.length - 1; i > 0; i--) { j = Math.floor(rnd() * (i + 1)); x = r[i]; r[i] = r[j]; r[j] = x; } return r; };
  function neufs(liste, cle, vus, rnd, n) {        // n éléments au hasard, de préférence jamais vus dans la mission
    var libres = liste.filter(function (x) { return !vus[cle(x)]; });
    if (libres.length < n) { liste.forEach(function (x) { delete vus[cle(x)]; }); libres = liste; }
    return M.melange(libres, rnd);
  }
  M.GEN = {
    picto: function (m, rnd, vus) {
      var p = neufs(M.PICTOS, function (x) { return 'p' + x.id; }, vus, rnd, 1)[0]; vus['p' + p.id] = 1;
      var autres = M.melange(M.PICTOS.filter(function (x) { return x !== p; }), rnd).slice(0, 2);
      if (m.sens === 'mot') return { t: 'choix', img: 'clp_' + p.id, txt: 'Que veut dire ce pictogramme ?', savoir: p.savoir,
        options: [{ mot: p.mot, ok: 1 }].concat(autres.map(function (a) { return { mot: a.mot, aide: 'Non. Regarde bien le dessin dans le losange rouge.' }; })) };
      return { t: 'choix', txt: 'Quel pictogramme veut dire « ' + p.mot.split(/[ \u00a0]:/)[0] + ' » ?', savoir: p.savoir, tuiles: 1,
        options: [{ img: 'clp_' + p.id, mot: '', nom: p.mot.split(/[ \u00a0]:/)[0], ok: 1 }].concat(autres.map(function (a) { return { img: 'clp_' + a.id, mot: '', nom: a.mot.split(/[ \u00a0]:/)[0], aide: 'Non : celui-ci veut dire « ' + a.mot + ' ».' }; })) };
    },
    outil: function (m, rnd, vus) {
      var o = neufs(M.OUTILS, function (x) { return 'o' + x.img; }, vus, rnd, 1)[0]; vus['o' + o.img] = 1;
      var autres = M.melange(M.OUTILS.filter(function (x) { return x !== o; }), rnd).slice(0, 2);
      if (m.sens === 'usage') return { t: 'choix', img: o.img, txt: o.nom + ' : à quoi ça sert ?', savoir: o.savoir,
        options: [{ mot: 'À ' + o.pour, ok: 1 }].concat(autres.map(function (a) { return { mot: 'À ' + a.pour, aide: 'Non : pour ' + a.pour + ', il faut ' + a.nom.charAt(0).toLowerCase() + a.nom.slice(1) + '.' }; })) };
      return { t: 'choix', txt: 'De quoi le pompier a-t-il besoin pour ' + o.pour + ' ?', savoir: o.savoir, tuiles: 1,
        options: [{ img: o.img, mot: o.nom, ok: 1 }].concat(autres.map(function (a) { return { img: a.img, mot: a.nom, aide: 'Non : ' + a.nom.charAt(0).toLowerCase() + a.nom.slice(1) + (/^Les | et /.test(a.nom) ? ' servent à ' : ' sert à ') + a.pour + '.' }; })) };
    }
  };
  // la manche telle qu'on la joue : les tirages sont faits, les réponses mélangées
  M.concret = function (m, rnd, vus) {
    var d = m.gen ? M.GEN[m.gen](m, rnd, vus) : m, k, r = {};
    for (k in d) r[k] = d[k];
    if (m.gen) { r.txt = typo(r.txt); r.savoir = typo(r.savoir); r.options.forEach(function (o) { if (o.aide) o.aide = typo(o.aide); if (o.mot) o.mot = typo(o.mot); }); }
    if (r.t === 'choix' && !r.fixe) r.options = M.melange(r.options, rnd);
    if (r.t === 'tri') {
      var cle = function (x) { return 't' + x.mot; }, pile = neufs(r.items, cle, vus, rnd, r.n), pris = [], bacs = {};
      pile.forEach(function (x) { if (pris.length < r.n && !bacs[x.bac]) { bacs[x.bac] = 1; pris.push(x); } });          // d'abord une carte de chaque case
      pile.forEach(function (x) { if (pris.length < r.n && pris.indexOf(x) < 0) pris.push(x); });
      pris.forEach(function (x) { vus[cle(x)] = 1; });
      r.items = M.melange(pris, rnd);
    }
    if (r.t === 'ordre') { var o; do { o = M.melange(r.etapes.map(function (e, i) { return i; }), rnd); } while (o.every(function (v, i) { return v === i; })); r.melange = o; }
    return r;
  };

  // La typographie française, posée une fois pour toutes : une espace insécable avant ? ! : ; et », et après «.
  function typo(s) { return s.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function partout(o) {
    if (!o || typeof o !== 'object') return;
    Object.keys(o).forEach(function (k) {
      if (typeof o[k] === 'string') { if (/^(txt|dire|savoir|aide|mot|nom|retenir|dit|indice|pour)$/.test(k)) o[k] = typo(o[k]); }
      else if (k === 'aussi') Object.keys(o[k]).forEach(function (b) { o[k][b] = typo(o[k][b]); });
      else partout(o[k]);
    });
  }
  partout([M.MISSIONS, M.PIECES, M.PICTOS, M.OUTILS, TENUE]);
  M.typo = typo; M.typographie = function (o) { partout(o); };
  M.GRADES = [[0, 'Jeune recrue'], [2, 'Sapeur'], [4, 'Caporal'], [6, 'Sergent'], [8, 'Capitaine']];

  if (typeof module !== 'undefined' && module.exports) module.exports = M; else window.Pompiers = M;
})();
