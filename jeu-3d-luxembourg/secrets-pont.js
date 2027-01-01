/* Le Luxembourg en vrai : les mesures du pont Adolphe, le calcul d'un arc de pierre, et les textes des trois secrets. Aucun dessin ici.
 * Les mesures et leurs sources : outils-jeux/sources.md. verifier.js refait chaque réponse. */
(function (racine) {
  'use strict';
  var S = { ARCHE: 84.65, COTE: 21.6, PETITE: 5.4, VIDE: 6, TABLIER: 42, LARGE0: 16, LARGE: 18.7, LONG: 153, PASSERELLE: 154, PLANCHER: 4, CAGE: 3.8 };

  /* Un arc : n pierres posées le long de y = h (1 − |u|^p), u de −1 à 1. p = 1 : un toit pointu ; p ≈ 2 : une chaîne retournée ; p grand : une boîte. */
  S.arc = function (n, p, demi, h, e) {
    var y = function (u) { return h * (1 - Math.pow(Math.abs(u), p)); }, F = [], total = 0, K = 1200, i, u, a, b;
    for (i = 0; i <= K; i++) { u = -1 + 2 * i / K; b = [u * demi, y(u)]; if (i) total += Math.hypot(b[0] - a[0], b[1] - a[1]); F.push([b[0], b[1], total]); a = b; }
    var en = function (s) { var g = 0, d = K; while (d - g > 1) { var m = g + d >> 1; if (F[m][2] < s) g = m; else d = m; } var k = (s - F[g][2]) / (F[d][2] - F[g][2] || 1), tx = F[d][0] - F[g][0], ty = F[d][1] - F[g][1], l = Math.hypot(tx, ty); return { x: F[g][0] + tx * k, y: F[g][1] + ty * k, nx: -ty / l, ny: tx / l }; };
    // au joint, la direction moyenne des deux pierres voisines ; au sommet d'un toit pointu elle est droite
    var J = []; for (i = 0; i <= n; i++) { var q = en(total * i / n), v = en(Math.max(0, total * i / n - total / n / 3)), w = en(Math.min(total, total * i / n + total / n / 3)), nx = v.nx + w.nx, ny = v.ny + w.ny, l = Math.hypot(nx, ny); nx /= l; ny /= l; J.push([[q.x - nx * e / 2, q.y - ny * e / 2], [q.x + nx * e / 2, q.y + ny * e / 2]]); }
    var P = []; for (i = 0; i < n; i++) { var c = [J[i][0], J[i][1], J[i + 1][1], J[i + 1][0]], A = 0, cx = 0, cy = 0; c.forEach(function (r, k) { var t = c[(k + 1) % 4], z = r[0] * t[1] - t[0] * r[1]; A += z; cx += (r[0] + t[0]) * z; cy += (r[1] + t[1]) * z; }); P.push({ coins: c, x: cx / 3 / A, y: cy / 3 / A, poids: Math.abs(A / 2) }); }
    return { joints: J, pierres: P, n: n };
  };
  /* L'arc tient s'il existe un chemin de forces qui reste dans la pierre (la règle des maçons : la pierre pousse, elle ne tire pas). charges : [[numéro de pierre, poids]…]. Rend ce chemin, ou null. */
  S.chemin = function (A, charges) {
    var n = A.n, W = A.pierres.map(function (p) { return p.poids; }), X = A.pierres.map(function (p) { return p.x; }), J = A.joints, tout = 0; (charges || []).forEach(function (c) { W[c[0]] += c[1]; }); W.forEach(function (w) { tout += w; });
    var M = 9, mieux = null, marge = -1;
    for (var a = 0; a <= M; a++) for (var b = 0; b <= M; b++) {
      var g = J[0], d = J[n], pa = .04 + .92 * a / M, pb = .04 + .92 * b / M, x0 = g[0][0] + (g[1][0] - g[0][0]) * pa, y0 = g[0][1] + (g[1][1] - g[0][1]) * pa, x1 = d[0][0] + (d[1][0] - d[0][0]) * pb, y1 = d[0][1] + (d[1][1] - d[0][1]) * pb;
      for (var k = 0; k < 200; k++) {
        var H = tout * .06 * Math.pow(1.02, k), V = 0, i; for (i = 0; i < n; i++) V += W[i] * (x1 - X[i]); V = (V + H * (y1 - y0)) / (x1 - x0);      // la poussée au pied gauche
        var x = x0, y = y0, m = 1, L = [[x0, y0]]; for (i = 0; i < n && m > marge; i++) { var ny = y + V / H * (X[i] - x); x = X[i]; y = ny; L.push([x, y]); V -= W[i]; if (i === n - 1) break; var s = V / H, q = J[i + 1], dx = q[1][0] - q[0][0], dy = q[1][1] - q[0][1], t = (y + s * (q[0][0] - x) - q[0][1]) / (dy - s * dx); m = Math.min(m, t, 1 - t); }
        if (m > marge) { marge = m; L.push([x1, y1]); mieux = L; } } }
    return marge > .035 ? { ligne: mieux, marge: marge } : null;
  };
  // les trois arcs du jeu : demi-ouverture, hauteur, épaisseur en mètres
  S.ARCS = [{ n: 9, p: 2.2, demi: 1.5, h: 2.1, e: .42 }, { n: 13, demi: 1.5, h: 2.1, e: .17, min: 1, max: 5, depart: 4.6 }, { n: 9, p: 2.1, demi: 1.7, h: 1.75, e: .26, charge: 2, poids: .8 }];
  S.faire = function (i, p) { var a = S.ARCS[i]; return S.arc(a.n, p || a.p, a.demi, a.h, a.e); };
  // une chaîne pendue, puis retournée : même ouverture, même hauteur que l'arc
  S.chaine = function (demi, h, u) { var a = .01, b = 6, i, k; for (i = 0; i < 60; i++) { k = (a + b) / 2; if ((Math.cosh(k) - 1) / k > h / demi) b = k; else a = k; } return h * (1 - (Math.cosh(k * u) - 1) / (Math.cosh(k) - 1)); };
  S.PAS = .5; S.RUBAN = 5;
  // sur place : la mesure de l'enfant, comparée à la vraie longueur de la passerelle
  S.juger = function (pas, cm) { var m = pas * cm / 100, e = Math.abs(m - S.PASSERELLE) / S.PASSERELLE; return { metres: m, bien: e <= .12, ecart: Math.round(Math.abs(m - S.PASSERELLE)), trop: m > S.PASSERELLE }; };

  var PIERRE = { formule: 'une arche solide = une chaîne pendue, puis retournée', sert: 'Les ponts, les tunnels et les igloos se servent de cette forme. Même ton pied a une voûte.', vrai: 'Laisse pendre un collier entre tes deux mains et prends-le en photo. Retourne la photo : voilà une arche.' }, OUTIL = { formule: 'temps total = fabriquer une fois + déplacer à chaque fois', sert: 'Un moule à gâteau, un pochoir, une boucle dans un programme : on prépare une fois, on s’en sert souvent.', vrai: 'Découpe un pochoir en carton. Il prend du temps, puis chaque dessin va très vite.' };
  S.LISTE = [
    { id: 'arc', lieu: 'L’arche de pierre', nom: 'Le secret de l’arche', signe: 'Des pierres sans colle, sur du bois. Et si on enlève le bois ?', bouton: 'Construire l’arche', formule: PIERRE.formule, sert: PIERRE.sert, vrai: PIERRE.vrai,
      petit: { q: 'Quel pont tient debout ?', choix: [['arcPlein', 'Celui-ci'], ['arcTrou', 'Celui-là']], bon: 0, aide: 'Oh ! Il manque une pierre, et tout tombe.', histoire: 'Oui ! Les pierres se serrent l’une contre l’autre, et le pont tient.', vrai: 'Poussez vos mains l’une contre l’autre, avec un ami. Ça tient !' },
      cp: { q: 'Il y a 5 pierres à gauche, 5 pierres à droite, et 1 pierre tout en haut. Combien de pierres en tout ?', objets: ['pierre', 5, 1, 5], choix: [10, 11, 12], bon: 11, aide: '5 et 5 font 10. N’oublie pas celle du haut !', histoire: 'La pierre du haut est la dernière posée. Après elle, l’arche tient toute seule.', formule: '5 + 1 + 5 = 11' },
      ce2: { q: 'Une petite arche a 9 pierres. Combien de pierres pour 4 petites arches ?', bon: 36, unite: 'pierres', aide: '4 fois 10 font 40. Enlève 4.', histoire: 'Toutes ces pierres tiennent sans colle : elles se serrent l’une contre l’autre.', formule: '4 × 9 = 36' },
      niveaux: [
        { q: 'Pose toutes les pierres, à gauche et à droite, puis enlève le bois.', formule: 'pierre contre pierre, toutes se poussent : l’arche tient', sert: 'Chaque pierre veut tomber, et ses voisines l’en empêchent. Il n’y a pas besoin de colle.', vrai: 'Avec un grand, essaie : des livres serrés entre tes deux mains tiennent en l’air, sans colle.',
          aide: 'Il manque des pierres : rien ne les pousse. Remplis tout l’arc, jusqu’à celle du milieu, puis enlève le bois.',
          histoire: 'La dernière pierre, en haut, s’appelle la clé de voûte. Avant elle, l’arche a besoin du bois. Après elle, l’arche tient toute seule.' },
        { q: 'Ces pierres sont très fines. Change la forme de l’arche, puis enlève le bois. Quelle forme tient ?',
          aide: 'Regarde la chaîne qui pend : chaque maillon tire sur l’autre. Donne à l’arche la même forme, à l’envers.',
          histoire: 'Vers 1675, l’Anglais Robert Hooke l’a compris : une chaîne tire partout, une arche pousse partout. C’est la même forme, à l’envers. La ligne jaune montre par où passe la force.' },
        { q: 'Un gros sac est posé à gauche. Sans le bois, l’arche tombera. Où poser le deuxième sac, aussi lourd, pour qu’elle tienne ?', formule: 'un poids d’un côté = le même poids de l’autre côté', sert: 'Un sac à dos, un bateau, un manège qui se balance : on répartit la charge.', vrai: 'Porte un sac lourd d’une main, puis deux sacs égaux, un dans chaque main. Que fait ton dos ?',
          aide: 'À gauche, le poids écrase l’arche de travers. Va de l’autre côté du milieu pour pousser dans l’autre sens.',
          histoire: 'Voilà pourquoi on pose les pierres des deux côtés à la fois : l’arche ne penche jamais.' }] },
    { id: 'bois', lieu: 'Les poutres', nom: 'Le secret des deux arches', signe: 'De grosses poutres, sous un pont de pierre. À quoi ont-elles servi ?', bouton: 'Remonter le temps', formule: OUTIL.formule, sert: OUTIL.sert, vrai: OUTIL.vrai,
      petit: { q: 'Qui porte les pierres, quand on construit le pont ?', choix: [['ballon', 'Le ballon'], ['boisPorte', 'Le bois']], bon: 1, aide: 'Le ballon est bien trop léger ! Cherche plus solide.', histoire: 'Oui, le bois ! Après, on l’enlève, et le pont tient tout seul.', vrai: 'Pose des cubes sur un coussin, puis sur une table. Où tiennent-ils mieux ?' },
      cp: { q: '10 poutres portent l’arche. On en a déjà enlevé 6. Combien de poutres reste-t-il ?', objets: ['poutre', 'xxxxxxoooo'], choix: [3, 4, 5], bon: 4, aide: 'Les poutres pâles sont parties. Compte les autres.', histoire: 'Quand l’arche est finie, on enlève le bois, et le pont tient tout seul.', formule: '10 − 6 = 4' },
      ce2: { q: 'Imagine une arche en 3 couches de pierres. Chaque couche pèse 200 tonnes. Combien de tonnes en tout ?', bon: 600, unite: 'tonnes', aide: '3 fois 2 centaines, cela fait 6 centaines.', histoire: 'Le bois ne porte que la première couche. Après, la première couche aide à porter les autres.', formule: '3 × 200 = 600' },
      niveaux: [
        { q: 'Nous sommes en 1901. Il faut deux arches, et tu n’as qu’un seul grand bois pour porter les pierres. Construis les deux !', formule: 'fabriquer une fois, s’en servir deux fois',
          aide: 'Quand la première arche est finie, elle n’a plus besoin du bois. Baisse-le, glisse-le de l’autre côté, puis remonte-le.',
          histoire: 'C’est vraiment ce qu’ils ont fait. L’ingénieur Paul Séjourné a dessiné deux arches fines côte à côte. Le même bois a servi deux fois : on l’a glissé sans le démonter.' },
        { q: 'On pose les pierres en 3 couches. Le bois porte seulement la première : après, elle porte les autres. Imagine une arche de 900 tonnes, en 3 couches égales. Combien de tonnes porte le bois ?', bon: 300, unite: 'tonnes', formule: 'charge du bois = poids total ÷ nombre de couches', sert: 'Couper un gros travail en étapes : chaque étape finie aide la suivante.', vrai: 'Range une chambre en trois fois. Après la première, il y a déjà de la place pour la deuxième.',
          aide: 'Partage 900 tonnes en 3 couches égales : 900 ÷ 3 = 300.',
          histoire: 'Un bois qui porte trois fois moins peut être plus léger. Les vraies arches ont bien été construites en trois couches ; 900 tonnes, c’est un nombre pour compter.' },
        { q: 'Imagine : fabriquer le bois prend 60 jours. Le glisser prend 10 jours. Combien de jours pour le bois, si on construit 5 arches ?', bon: 100, unite: 'jours',
          aide: 'On le fabrique une seule fois : 60 jours. Puis on le glisse 4 fois, car il est déjà en place pour la première : 60 + 4 × 10 = 100.',
          histoire: 'En fabriquant un bois neuf à chaque arche, il faudrait 5 × 60 = 300 jours. Un bon outil prend du temps au début, et en rend ensuite.' }] },
    { id: 'pas', lieu: 'Le ruban par terre', nom: 'Le secret du pas', signe: 'Un ruban est posé par terre, avec des traces de pas. Quelqu’un a mesuré quelque chose.', bouton: 'Compter mes pas', formule: 'longueur = nombre de pas × longueur d’un pas', sert: 'Une chambre, un jardin, un pont : tu as toujours un mètre avec toi, ce sont tes jambes.', vrai: 'Mesure 5 mètres au sol avec un grand. Compte tes pas, puis cherche la longueur d’un seul.',
      petit: { q: 'Touche les traces de tes pieds !', choix: [['tracePieds', 'Ces traces'], ['traceOiseau', 'Ces traces-là']], bon: 0, aide: 'Ce sont les pattes d’un oiseau. Cui-cui !', histoire: 'Oui, des pieds ! On peut compter ses pas pour mesurer le pont.', vrai: 'Traverse ta chambre en comptant tes pas avec un grand.' },
      cp: { q: 'Tu fais 6 pas pour aller, et 6 pas pour revenir. Combien de pas en tout ?', objets: ['pas', 6, 6], choix: [11, 12, 13], bon: 12, aide: '6 et 4 font 10. Il en reste 2.', histoire: 'Tes pas sont une règle que tu as toujours avec toi.', formule: '6 + 6 = 12' },
      ce2: { q: 'En 2 pas, tu avances de 1 mètre. Combien de pas pour avancer de 25 mètres ?', bon: 50, unite: 'pas', aide: 'Pour chaque mètre, il faut 2 pas. Combien font 25 et 25 ?', histoire: 'On peut mesurer un jardin ou un pont en comptant seulement ses pas.', formule: '25 × 2 = 50' },
      niveaux: [
        { q: 'Le ruban mesure 5 mètres. Avance pas à pas jusqu’au bout, et compte.', bon: 10, choix: [8, 10, 12], unite: 'pas', suite: 'Combien de pas pour 5 mètres ?',
          aide: 'Regarde les traces : il y a 2 pas dans chaque mètre. 5 mètres, c’est 5 × 2 pas.',
          histoire: '10 pas font 5 mètres : un pas fait 50 centimètres. Les tiens sont peut-être plus courts ou plus longs : il faut les mesurer une fois.' },
        { q: 'Une passerelle est cachée sous la route, entre les deux arches. Elle mesure 154 mètres. Combien de pas de 50 centimètres pour la traverser ?', bon: 308, unite: 'pas',
          aide: 'Dans 1 mètre, il y a 2 pas de 50 centimètres. Dans 154 mètres : 154 × 2 = 308.',
          histoire: 'Elle est accrochée sous la route depuis 2017. Les piétons et les vélos traversent la vallée dans le pont, à l’abri des voitures.' },
        { q: 'Tu traverses un parc en 240 pas. Un de tes pas mesure 60 centimètres. Quelle est la longueur du parc ?', bon: 144, unite: 'm',
          aide: '240 × 60 = 14 400 centimètres. 100 centimètres font 1 mètre : 144 mètres.',
          histoire: 'Pour être plus juste, refais la mesure trois fois et prends le nombre du milieu. Les savants font pareil.' }] }];
  if (typeof module === 'object' && module.exports) module.exports = S; else racine.Secrets = S;
})(this);
