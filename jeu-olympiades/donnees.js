// Les olympiades des animaux : tout ce que le jeu sait, en données. Neuf épreuves à 4 ans, onze à 7 ans.
// Sortes de manches. Réflexion : choix (une question, des réponses), tri (ranger des cartes dans deux cases),
// ordre (classer, monter sur le podium, composer un relais), suite (refaire les gestes de l'échauffement), pouls (compter les battements).
// Adresse : moment (appuyer au bon moment : saut, passage du témoin), lancer (doser sa force), sprint (appuyer vite, ou doucement),
// depart (attendre le feu vert), chrono (arrêter le chronomètre sur la ligne), parcours (dessus, dessous, autour, entre), lacets.
// Une manche peut être écrite en entier, tirée d'un paquet ({ pioche }), tirée parmi plusieurs ({ un }) ou fabriquée ({ gen }).
// verifier.js (node) relit tout ce fichier et contrôle que chaque défi a une solution juste, et une seule.
(function () {
  'use strict';
  var M = { MISSIONS: { 4: [], 7: [] }, POOLS: {}, GEN: {} };
  var ANIMAUX = { grenouille: 'Bondi', lapin: 'Flèche', tortue: 'Douce', renard: 'Roux', ours: 'Bouba', souris: 'Mimi' };
  var COUREURS = ['lapin', 'tortue', 'renard', 'ours', 'souris'];
  M.ANIMAUX = ANIMAUX; M.COUREURS = COUREURS;
  M.GRADES = ['Jeune sportif', 'Espoir du stade', 'Champion', 'Grand champion', 'Légende du stade'];

  // le nom de chaque objet dessiné (dit à voix haute à 4 ans)
  M.MOTS = { ballonFoot: 'Le ballon de football', ballonBasket: 'Le ballon de basket', ballonRugby: 'Le ballon de rugby', balleTennis: 'La balle de tennis', raquette: 'La raquette', raquettePing: 'La raquette de ping-pong',
    volant: 'Le volant', lunettes: 'Les lunettes de natation', palmes: 'Les palmes', velo: 'Le vélo', casque: 'Le casque', ski: 'Les skis', patin: 'Le patin à glace', luge: 'La luge', crosse: 'La crosse de hockey',
    surf: 'La planche de neige', judo: 'Le kimono de judo', epee: 'L’épée d’escrime', arc: 'L’arc', voilier: 'Le voilier', ruban: 'Le ruban de gymnastique', haltere: 'L’haltère', haie: 'La haie', gourde: 'La gourde',
    baskets: 'Les baskets', bottes: 'Les bottes de pluie', chaussons: 'Les chaussons', serviette: 'La serviette', tenue: 'Le short et le maillot', manteau: 'Le gros manteau', gateau: 'Le gâteau', robot: 'Le robot',
    soda: 'Le soda', eau: 'Le verre d’eau', or: 'La médaille d’or', argent: 'La médaille d’argent', bronze: 'La médaille de bronze', temoin: 'Un témoin', coupe: 'Une coupe' };
  M.GESTES = { gSaut: 'Saute comme la grenouille', gAiles: 'Bats des ailes comme l’oiseau', gChat: 'Fais le dos rond comme le chat', gOurs: 'Lève les bras comme l’ours' };
  M.OU = { dessus: 'par-dessus', dessous: 'dessous', autour: 'autour', entre: 'entre les deux' };

  /* ───────── petits outils ───────── */
  M.alea = function (g) { var s = g >>> 0 || 1; return function () { s = (s + 0x6D2B79F5) | 0; var t = Math.imul(s ^ (s >>> 15), 1 | s); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  function ent(rnd, a, b) { return a + Math.floor(rnd() * (b - a + 1)); }
  function mele(t, rnd) { var r = t.slice(), i, j, x; for (i = r.length - 1; i > 0; i--) { j = Math.floor(rnd() * (i + 1)); x = r[i]; r[i] = r[j]; r[j] = x; } return r; }
  function tire(t, k, rnd) { return mele(t, rnd).slice(0, k); }
  function dix(x) { return Math.floor(x / 10) + ',' + (x % 10); }          // 124 dixièmes -> « 12,4 »
  function clone(x) { return JSON.parse(JSON.stringify(x)); }
  // la typographie française : une espace insécable avant ? ! : ; et dans les guillemets
  function typo(x) {
    if (typeof x === 'string') return x.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (cm|m|s|ans|points?|dixièmes?|secondes?)\b/g, '$1\u00a0$2');
    if (Array.isArray(x)) return x.map(typo);
    if (x && typeof x === 'object') { Object.keys(x).forEach(function (k) { if (k !== 'vue' && k !== 'table') x[k] = typo(x[k]); }); }
    return x;
  }
  M.typo = typo; M.dix = dix; M.mele = mele;
  // une réponse écrite court : 'raquette*' = le dessin « raquette », et c'est la bonne ; ['Texte', 1] = un texte, et c'est le bon
  function reponses(liste) {
    return liste.map(function (r) {
      if (typeof r === 'string') { var ok = /\*$/.test(r), id = r.replace(/\*$/, ''); return { img: id, mot: ANIMAUX[id] || M.MOTS[id], ok: ok }; }
      if (Array.isArray(r)) return { mot: r[0], ok: !!r[1] };
      return r;
    });
  }
  function Q(txt, img, rep, savoir, aide) { var d = { t: 'choix', txt: txt, rep: rep, savoir: savoir }; if (img) { if (typeof img === 'string') d.img = img; else d.vue = img; } if (aide) d.aide = aide; return d; }

  /* ───────── 4 ans : les paquets de questions ───────── */
  M.POOLS.materiel = [
    Q('Avec quoi joue-t-on au football ?', null, ['ballonFoot*', 'raquette', 'palmes'], 'Au football, on pousse le ballon rond avec les pieds.'),
    Q('Quel ballon faut-il pour le basket ?', null, ['ballonBasket*', 'ballonFoot', 'ballonRugby'], 'Le ballon de basket est orange. On le lance dans le panier.'),
    Q('Avec quoi joue-t-on au tennis ?', null, ['raquette*', 'crosse', 'haltere'], 'Au tennis, on frappe la balle avec une raquette.'),
    Q('Quel ballon faut-il pour le rugby ?', null, ['ballonRugby*', 'ballonBasket', 'balleTennis'], 'Le ballon de rugby est ovale, comme un œuf.'),
    Q('Que met-on sur les yeux pour nager ?', null, ['lunettes*', 'casque', 'ski'], 'Avec les lunettes de natation, on voit bien sous l’eau.'),
    Q('Que met-on sur la tête pour faire du vélo ?', null, ['casque*', 'lunettes', 'chaussons'], 'À vélo, le casque protège la tête si on tombe.'),
    Q('Avec quoi glisse-t-on sur la neige ?', null, ['ski*', 'velo', 'palmes'], 'Les skis glissent sur la neige. Tout schuss !'),
    Q('Avec quoi glisse-t-on sur la glace ?', null, ['patin*', 'baskets', 'bottes'], 'Le patin a une lame qui glisse sur la glace.'),
    Q('Quelle balle faut-il pour le tennis ?', null, ['balleTennis*', 'ballonFoot', 'volant'], 'La balle de tennis est petite, jaune, et elle rebondit bien.')
  ];
  M.POOLS.parcours = [
    { t: 'parcours', sc: 'haie', ou: 'dessus', txt: 'Saute par-dessus la haie.', savoir: 'Hop ! Bondi passe par-dessus la haie.' },
    { t: 'parcours', sc: 'haie', ou: 'dessous', txt: 'Passe sous la haie.', savoir: 'Bondi se baisse et passe dessous.' },
    { t: 'parcours', sc: 'haie', ou: 'autour', txt: 'Fais le tour de la haie : passe autour.', savoir: 'Bondi contourne la haie : elle passe autour.' },
    { t: 'parcours', sc: 'pont', ou: 'dessus', txt: 'Passe sur le pont.', savoir: 'Bondi marche sur le pont, tout en haut.' },
    { t: 'parcours', sc: 'pont', ou: 'dessous', txt: 'Passe sous le pont.', savoir: 'Bondi passe sous le pont.' },
    { t: 'parcours', sc: 'plot', ou: 'autour', txt: 'Tourne autour du plot.', savoir: 'Bondi tourne autour du plot, sans le toucher.' },
    { t: 'parcours', sc: 'plot', ou: 'dessus', txt: 'Saute par-dessus le plot.', savoir: 'Hop ! Bondi saute par-dessus le plot.' },
    { t: 'parcours', sc: 'plots', ou: 'entre', txt: 'Passe entre les deux plots.', savoir: 'Bondi passe entre les deux plots, bien au milieu.' },
    { t: 'parcours', sc: 'plots', ou: 'autour', txt: 'Ne passe pas entre les plots : passe autour.', savoir: 'Bondi fait le tour des plots : elle passe autour.' }
  ];
  var P = M.POOLS.parcours;
  M.SAC = { oui: ['gourde', 'serviette', 'tenue', 'baskets'], non: ['gateau', 'robot', 'manteau', 'bottes'] };

  /* ───────── 4 ans : les manches fabriquées ───────── */
  // l'arrivée d'une course : qui est premier, deuxième, dernier ?
  M.GEN.arrivee = function (rnd, sp, vus) {
    var tr, ordre, n = 0; vus.arrivees = vus.arrivees || {};
    do { tr = tire(COUREURS, 3, rnd); ordre = mele(tr, rnd); n++; } while (n < 30 && vus.arrivees[ordre.join()]);
    vus.arrivees[ordre.join()] = 1;
    var q = sp.q, k = q === 'premier' ? 0 : q === 'deuxieme' ? 1 : 2, nom = ANIMAUX[ordre[k]];
    return { t: 'choix', vue: { s: 'arrivee', couloirs: tr, ordre: ordre }, fixe: true,
      txt: q === 'premier' ? 'Qui arrive le premier ?' : q === 'deuxieme' ? 'Qui arrive le deuxième ?' : 'Qui arrive le dernier ?',
      rep: tr.map(function (a) { return { img: a, mot: ANIMAUX[a], ok: a === ordre[k] }; }),
      aide: q === 'premier' ? 'Le premier est celui qui passe la ligne avant les autres. Regarde bien !' : q === 'deuxieme' ? 'Le deuxième arrive juste après le premier. Regarde bien !' : 'Le dernier est le plus loin de la ligne. Regarde bien !',
      savoir: q === 'premier' ? 'Oui ! ' + nom + ' passe la ligne avant les autres, en premier.' : q === 'deuxieme' ? 'Oui ! ' + nom + ' arrive juste après, en deuxième.' : 'Oui ! ' + nom + ' arrive après les deux autres, en dernier.' };
  };
  M.GEN.podium = function (rnd, sp, vus) {
    var tr, ordre, k = 0; vus.podiums = vus.podiums || {};
    do { tr = tire(COUREURS, 3, rnd); ordre = mele(tr, rnd); k++; } while (k < 30 && vus.podiums[ordre.join()]);
    vus.podiums[ordre.join()] = 1;
    return { t: 'ordre', forme: 'podium', vue: { s: 'arrivee', couloirs: tr, ordre: ordre }, places: ['1', '2', '3'], bon: ordre,
      cartes: tr.map(function (a) { return { id: a, img: a, mot: ANIMAUX[a] }; }),
      txt: 'Tout le monde sur le podium ! Touche le premier, puis le deuxième, puis le troisième.', aide: 'Le premier monte tout en haut, au milieu. Regarde encore l’arrivée.',
      savoir: 'Le premier est tout en haut, le deuxième à côté, le troisième sur la petite marche.' };
  };
  M.GEN.course = function (rnd, sp) {
    var tr = tire(COUREURS, 2, rnd), vite = tr[ent(rnd, 0, 1)], lent = tr[0] === vite ? tr[1] : tr[0], bon = sp.q === 'vite' ? vite : lent;
    return { t: 'choix', vue: { s: 'course', a: tr[0], b: tr[1], vite: vite }, fixe: true,
      txt: sp.q === 'vite' ? 'Regarde-les courir. Qui va vite ?' : 'Regarde-les courir. Qui va lentement ?',
      rep: tr.map(function (a) { return { img: a, mot: ANIMAUX[a], ok: a === bon }; }),
      aide: sp.q === 'vite' ? 'Celui qui va vite file comme le vent. Regarde encore !' : 'Celui qui va lentement prend tout son temps. Regarde encore !',
      savoir: sp.q === 'vite' ? ANIMAUX[vite] + ' file comme le vent : ça, c’est aller vite !' : ANIMAUX[lent] + ' prend tout son temps : ça, c’est aller lentement.' };
  };
  M.GEN.suite = function (rnd, sp) {
    var g = Object.keys(M.GESTES), s = [], i, x;
    for (i = 0; i < sp.n; i++) { do { x = g[ent(rnd, 0, g.length - 1)]; } while (i && x === s[i - 1]); s.push(x); }
    return { t: 'suite', gestes: s, txt: sp.n < 3 ? 'On s’échauffe ! Regarde bien Bondi, puis refais les gestes dans le même ordre.' : 'Encore ! Regarde les ' + sp.n + ' gestes, puis refais-les dans le même ordre.',
      aide: 'Ce n’était pas ce geste. Regarde encore, je te remontre.', savoir: 'Bravo ! Tes muscles sont tout chauds, prêts pour le sport.' };
  };
  M.GEN.sac = function (rnd) {
    var c = tire(M.SAC.oui, 3, rnd).map(function (x) { return { img: x, mot: M.MOTS[x], bac: 'oui' }; }).concat(tire(M.SAC.non, 2, rnd).map(function (x) { return { img: x, mot: M.MOTS[x], bac: 'non' }; }));
    return { t: 'tri', bacs: [{ id: 'oui', mot: 'Dans le sac', img: 'sac' }, { id: 'non', mot: 'Pas pour le sport', img: 'non' }], cartes: c,
      txt: 'On prépare le sac de sport. Est-ce que ça sert ? Touche le sac, ou la croix rouge.', aide: 'Réfléchis : est-ce que ça sert pour faire du sport ?', savoir: 'Le sac est prêt : une tenue, des baskets, une serviette et de l’eau.' };
  };

  /* ───────── 7 ans : les manches fabriquées ───────── */
  function temps(rnd, n) { var base = ent(rnd, 82, 140), t = [], x; while (t.length < n) { x = base + ent(rnd, 0, 14); if (t.indexOf(x) < 0) t.push(x); } return t; }
  M.GEN.tempsMin = function (rnd) {
    var tr = tire(COUREURS, 3, rnd), t = temps(rnd, 3), min = Math.min.apply(null, t), g = tr[t.indexOf(min)];
    return { t: 'choix', fixe: true, vue: { s: 'fiches', qui: tr, val: t.map(function (x) { return dix(x) + ' s'; }) }, txt: 'Voici les temps de la course. Qui a gagné ?',
      rep: tr.map(function (a, i) { return { img: a, mot: ANIMAUX[a], ok: t[i] === min }; }), aide: 'Attention : à la course, on gagne en mettant le moins de temps possible.',
      savoir: ANIMAUX[g] + ' gagne avec ' + dix(min) + ' secondes. À la course, c’est le plus petit temps qui gagne.' };
  };
  M.GEN.tempsOrdre = function (rnd, sp) {
    var tr = tire(COUREURS, sp.n, rnd), t = temps(rnd, sp.n), c = tr.map(function (a, i) { return { id: a, img: a, mot: ANIMAUX[a], val: dix(t[i]) + ' s', v: t[i] }; });
    return { t: 'ordre', places: ['1er', '2e', '3e', '4e'].slice(0, sp.n), cartes: c, bon: c.slice().sort(function (a, b) { return a.v - b.v; }).map(function (x) { return x.id; }),
      txt: 'Classe les coureurs, du plus rapide au plus lent.', aide: 'Le plus rapide a le plus petit temps. Compare d’abord les secondes, puis les dixièmes.',
      savoir: 'On compare d’abord les secondes. Si elles sont pareilles, on regarde les dixièmes, après la virgule.' };
  };
  M.GEN.tempsEcart = function (rnd) {
    var tr = tire(COUREURS, 2, rnd), a = ent(rnd, 82, 140), e = ent(rnd, 2, 6), b = a + e;
    return { t: 'choix', vue: { s: 'fiches', qui: tr, val: [dix(a) + ' s', dix(b) + ' s'] }, txt: 'Combien de temps sépare ' + ANIMAUX[tr[0]] + ' et ' + ANIMAUX[tr[1]] + ' ?',
      rep: [{ mot: e + ' dixièmes de seconde', ok: true }, { mot: e + ' secondes' }, { mot: (e + 10) + ' dixièmes de seconde' }], aide: 'Compte les dixièmes pour aller de ' + dix(a) + ' à ' + dix(b) + '.',
      savoir: 'De ' + dix(a) + ' à ' + dix(b) + ', il y a ' + e + ' dixièmes. Un dixième, c’est une seconde partagée en dix.' };
  };
  function longueurs(rnd, n) { var base = ent(rnd, 21, 38), t = [], x; while (t.length < n) { x = base + ent(rnd, 0, 11); if (t.indexOf(x) < 0) t.push(x); } return t; }
  M.GEN.regleLire = function (rnd, sp, vus) {
    var min, m, d, v, a, k = 0; vus.marques = vus.marques || {};
    do { min = ent(rnd, 1, 3); m = min + ent(rnd, 0, 2); d = ent(rnd, 1, 9); v = m * 10 + d; a = COUREURS[ent(rnd, 0, 4)]; k++; } while (k < 30 && (vus.marques[v] || vus.marques[a]));
    vus.marques[v] = vus.marques[a] = 1;
    var f1 = v + 10, f2 = m * 10 + (10 - d);
    if (f2 === v) f2 = v - 10 > 0 ? v - 10 : v + 20;
    return { t: 'choix', vue: { s: 'regle', min: min, max: min + 3, val: v / 10, qui: a }, txt: ANIMAUX[a] + ' vient de sauter. Lis sa marque sur la règle.',
      rep: [{ mot: dix(v) + ' m', ok: true }, { mot: dix(f1) + ' m' }, { mot: dix(f2) + ' m' }], aide: 'Trouve le dernier nombre de mètres avant le drapeau, puis compte les petits traits.',
      savoir: m + ' mètres et ' + d + ' dixièmes : ' + dix(v) + ' m. Chaque petit trait vaut un dixième de mètre, soit 10 cm.' };
  };
  M.GEN.longOrdre = function (rnd, sp) {
    var tr = tire(COUREURS, sp.n, rnd), t = longueurs(rnd, sp.n), c = tr.map(function (a, i) { return { id: a, img: a, mot: ANIMAUX[a], val: dix(t[i]) + ' m', v: t[i] }; });
    return { t: 'ordre', places: ['1er', '2e', '3e', '4e'].slice(0, sp.n), cartes: c, bon: c.slice().sort(function (a, b) { return b.v - a.v; }).map(function (x) { return x.id; }),
      txt: 'Classe les sauts, du plus long au plus court.', aide: 'Ici, le meilleur a la plus grande mesure. Compare les mètres, puis les dixièmes.',
      savoir: 'Au saut et au lancer, c’est la plus grande mesure qui gagne. À la course, c’est le plus petit temps.' };
  };
  M.GEN.longEcart = function (rnd) {
    var tr = tire(COUREURS, 2, rnd), b = ent(rnd, 21, 40), e = ent(rnd, 2, 5), a = b + e;
    return { t: 'choix', vue: { s: 'fiches', qui: tr, val: [dix(a) + ' m', dix(b) + ' m'] }, txt: 'Quel est l’écart entre le saut de ' + ANIMAUX[tr[0]] + ' et celui de ' + ANIMAUX[tr[1]] + ' ?',
      rep: [{ mot: e * 10 + ' cm', ok: true }, { mot: e + ' cm' }, { mot: e + ' m' }], aide: 'L’écart est de ' + e + ' dixièmes de mètre. Un dixième de mètre, c’est 10 cm.',
      savoir: dix(a) + ' − ' + dix(b) + ' = 0,' + e + ' m. ' + e + ' dixièmes de mètre, cela fait ' + e * 10 + ' cm.' };
  };
  // le tableau des médailles : quatre équipes, de l'or, de l'argent, du bronze
  var EQUIPES = [['lapin', 'Lapins'], ['renard', 'Renards'], ['ours', 'Ours'], ['souris', 'Souris'], ['tortue', 'Tortues']];
  M.EQUIPES = EQUIPES;
  M.total = function (e) { return e.or + e.ar + e.br; };
  M.premiere = function (eq) { return eq.slice().sort(function (a, b) { return b.or - a.or || b.ar - a.ar || b.br - a.br; })[0]; };
  M.GEN.medailles = function (rnd, sp) {
    var eq, q = sp.q, i, e, v, d, max, k = 0, top;
    do {
      eq = tire(EQUIPES, 4, rnd).map(function (x) { return { a: x[0], nom: x[1], or: ent(rnd, 0, 5), ar: ent(rnd, 0, 5), br: ent(rnd, 0, 5) }; });
      if (q === 'classement') { eq[1].or = eq[0].or = ent(rnd, 3, 5); eq[2].or = ent(rnd, 0, 2); eq[3].or = ent(rnd, 0, 2); eq[0].ar = ent(rnd, 3, 4); eq[1].ar = ent(rnd, 0, 2); eq[1].br = 5; eq[0].br = 0; eq = mele(eq, rnd); }
      max = Math.max.apply(null, eq.map(function (x) { return x.or; }));
      k++;
    } while (k < 200 && ((q === 'plusOr' && eq.filter(function (x) { return x.or === max; }).length !== 1) || eq.some(function (x) { return M.total(x) === 0; })));
    d = { t: 'choix', fixe: true, table: { eq: eq, total: q === 'trou' } };
    if (q === 'plusOr') {
      top = eq.filter(function (x) { return x.or === max; })[0];
      d.txt = 'Quelle équipe a gagné le plus de médailles d’or ?'; d.rep = eq.map(function (x) { return { img: x.a, mot: x.nom, ok: x === top }; });
      d.aide = 'Regarde seulement la colonne de l’or, la première.'; d.savoir = 'Les ' + top.nom + ' ont ' + max + ' médaille' + (max > 1 ? 's' : '') + ' d’or : c’est le plus grand nombre de la colonne.';
    } else if (q === 'classement') {
      top = M.premiere(eq);
      d.txt = 'Quelle équipe est première au classement ?'; d.rep = eq.map(function (x) { return { img: x.a, mot: x.nom, ok: x === top }; });
      d.aide = 'On regarde d’abord l’or. S’il y a égalité, on regarde l’argent.'; d.savoir = 'Deux équipes ont ' + top.or + ' médailles d’or. Avec plus d’argent, les ' + top.nom + ' passent devant.';
    } else if (q === 'total') {
      e = eq[ent(rnd, 0, 3)]; v = M.total(e);
      d.txt = 'Combien de médailles pour les ' + e.nom + ', en tout ?'; d.cible = e.a;
      d.rep = [{ mot: String(v), ok: true }, { mot: String(v + 1) }, { mot: String(v > 1 ? v - 1 : v + 2) }]; d.fixe = false;
      d.aide = 'Ajoute l’or, l’argent et le bronze de la ligne des ' + e.nom + '.'; d.savoir = e.or + ' + ' + e.ar + ' + ' + e.br + ' = ' + v + '. Les ' + e.nom + ' ont ' + v + ' médaille' + (v > 1 ? 's' : '') + ' en tout.';
    } else if (q === 'trou') {
      i = ent(rnd, 0, 3); e = eq[i]; v = e.br; d.table.trou = [i, 'br']; d.cible = e.a;
      d.txt = 'Il manque un nombre. Combien de médailles de bronze pour les ' + e.nom + ' ?';
      d.rep = [{ mot: String(v), ok: true }, { mot: String(v + 1) }, { mot: String(v + 2) }]; d.fixe = false;
      d.aide = 'Le total est ' + M.total(e) + '. Enlève l’or et l’argent : que reste-t-il ?'; d.savoir = M.total(e) + ' − ' + e.or + ' − ' + e.ar + ' = ' + v + '. Le total aide à retrouver le nombre caché.';
    } else {
      v = eq.reduce(function (s, x) { return s + x.ar; }, 0);
      d.txt = 'Combien de médailles d’argent ont été données en tout ?';
      d.rep = [{ mot: String(v), ok: true }, { mot: String(v + 2) }, { mot: String(v > 1 ? v - 1 : v + 3) }]; d.fixe = false;
      d.aide = 'Ajoute les quatre nombres de la colonne de l’argent, celle du milieu.'; d.savoir = eq.map(function (x) { return x.ar; }).join(' + ') + ' = ' + v + '. On a lu le tableau en colonne.';
    }
    return d;
  };

  /* ───────── 7 ans : les paquets de questions ───────── */
  var OUI = 'Oui', NON = 'Non';
  M.POOLS.arbitre = [
    Q('Football : le ballon est-il sorti du terrain ?', { s: 'ligne', sport: 'foot', ou: 'sur' }, [['Non, le jeu continue', 1], ['Oui, il y a touche']], 'Le ballon touche encore la ligne : il n’est pas sorti. Il doit la franchir en entier.', 'Regarde bien : le ballon touche encore la ligne blanche.'),
    Q('Football : le ballon est-il sorti du terrain ?', { s: 'ligne', sport: 'foot', ou: 'dehors' }, [['Oui, il y a touche', 1], ['Non, le jeu continue']], 'Le ballon a franchi toute la ligne : touche ! L’autre équipe le remet en jeu à la main.', 'Regarde bien : le ballon ne touche plus du tout la ligne.'),
    Q('Tennis : la balle retombe ici. Elle est…', { s: 'ligne', sport: 'tennis', ou: 'sur' }, [['Bonne', 1], ['Faute']], 'Au tennis, une balle qui touche la ligne est bonne. Même d’un tout petit bout !', 'Regarde bien : la balle touche la ligne blanche.'),
    Q('Tennis : la balle retombe ici. Elle est…', { s: 'ligne', sport: 'tennis', ou: 'dehors' }, [['Faute', 1], ['Bonne']], 'La balle retombe dehors, sans toucher la ligne : faute. Le point est pour l’autre.', 'Regarde bien : la balle ne touche pas la ligne.'),
    Q('Basket : le panier est-il marqué ?', { s: 'panier', dedans: true }, [[OUI, 1], [NON]], 'Le ballon traverse le cercle de haut en bas : panier !', 'Regarde où est le ballon : il est dans le filet.'),
    Q('Basket : le panier est-il marqué ?', { s: 'panier', dedans: false }, [[NON, 1], [OUI]], 'Le ballon rebondit à côté du cercle : pas de panier, le jeu continue.', 'Regarde où est le ballon : il n’est pas passé dans le cercle.'),
    Q('Basket : Roux tire de loin, derrière la grande ligne, et marque. Combien de points ?', { s: 'tir', loin: true }, [['3 points', 1], ['2 points'], ['1 point']], 'Derrière la grande ligne courbe, un panier vaut 3 points. Plus près, il vaut 2 points.', 'Plus le tir part de loin, plus il rapporte. Roux est derrière la ligne courbe.'),
    Q('Basket : Roux tire de près, devant la grande ligne, et marque. Combien de points ?', { s: 'tir', loin: false }, [['2 points', 1], ['3 points'], ['1 point']], 'Devant la grande ligne courbe, un panier vaut 2 points. De plus loin, il en vaut 3.', 'Les 3 points, c’est seulement derrière la ligne courbe. Roux est devant.'),
    Q('Saut en longueur : voici le pied au moment de sauter. Le saut compte-t-il ?', { s: 'planche', mord: true }, [['Non, le saut est mordu', 1], ['Oui, il compte']], 'Le pied dépasse la planche blanche et touche la bande rouge : le saut est mordu.', 'Regarde le bout du pied : il touche la bande rouge.'),
    Q('Saut en longueur : voici le pied au moment de sauter. Le saut compte-t-il ?', { s: 'planche', mord: false }, [['Oui, il compte', 1], ['Non, le saut est mordu']], 'Le pied reste avant la bande rouge : le saut est bon, on peut le mesurer.', 'Regarde le bout du pied : il ne touche pas la bande rouge.'),
    Q('Course : Flèche est partie alors que le feu est encore rouge. Que dit l’arbitre ?', { s: 'depart', feu: 'rouge', parti: true }, [['Faux départ', 1], ['Rien, tout va bien']], 'Partir avant le signal, c’est un faux départ. Tout le monde revient sur la ligne.', 'Le feu est rouge : le signal n’a pas encore été donné.'),
    Q('Course : le feu passe au vert et Flèche s’élance. Que dit l’arbitre ?', { s: 'depart', feu: 'vert', parti: true }, [['Rien, tout va bien', 1], ['Faux départ']], 'Flèche est partie au signal : le départ est bon. La course continue !', 'Le feu est vert : le signal a été donné.'),
    Q('Football : pendant le jeu, qui a le droit d’attraper le ballon avec les mains ?', 'ballonFoot', [['Le gardien, devant son but', 1], ['Tous les joueurs'], ['Personne']], 'Seul le gardien peut, dans sa surface. Les autres ne prennent le ballon à la main que pour la touche.', 'Un seul joueur porte des gants…')
  ];
  M.POOLS.relaisRegles = [
    Q('Dans un relais, que se passent les coureurs ?', 'temoin', [['Un témoin', 1], ['Un ballon'], ['Une médaille']], 'Le témoin est un petit bâton. On court avec, puis on le donne au suivant.'),
    Q('Le témoin tombe par terre. Que fait l’équipe ?', 'temoin', [['Elle le ramasse et repart', 1], ['Elle continue sans lui'], ['Elle abandonne la course']], 'Sans témoin, pas de relais ! On le ramasse vite et on repart.'),
    Q('Où doit-on se passer le témoin ?', 'temoin', [['Dans la zone de passage', 1], ['N’importe où sur la piste'], ['Après la ligne d’arrivée']], 'Le témoin se donne dans la zone de passage, marquée sur la piste. Ni avant, ni après.')
  ];
  // les relais à composer : des indices, un seul ordre possible. Indices : place (q court en p), pas (q ne court pas en p),
  // juste (a donne le témoin à b), avant (a court avant b).
  M.POOLS.relais = [
    { qui: ['renard', 'ours', 'tortue', 'lapin'], indices: [{ c: 'place', q: 'lapin', p: 4, mot: 'Flèche, la plus rapide, finit la course.' }, { c: 'place', q: 'renard', p: 1, mot: 'Roux part vite au signal : il prend le départ.' }, { c: 'juste', a: 'ours', b: 'tortue', mot: 'Bouba donne le témoin à Douce.' }] },
    { qui: ['souris', 'ours', 'tortue', 'lapin'], indices: [{ c: 'place', q: 'souris', p: 1, mot: 'Mimi prend le départ.' }, { c: 'juste', a: 'tortue', b: 'lapin', mot: 'Douce donne le témoin à Flèche.' }, { c: 'pas', q: 'ours', p: 4, mot: 'Bouba ne finit pas la course.' }] },
    { qui: ['souris', 'renard', 'ours', 'lapin'], indices: [{ c: 'juste', a: 'souris', b: 'renard', mot: 'Mimi donne le témoin à Roux.' }, { c: 'place', q: 'lapin', p: 4, mot: 'Flèche finit la course.' }, { c: 'pas', q: 'ours', p: 1, mot: 'Bouba ne prend pas le départ.' }] },
    { qui: ['tortue', 'renard', 'lapin', 'ours'], indices: [{ c: 'avant', a: 'tortue', b: 'ours', mot: 'Douce court avant Bouba.' }, { c: 'place', q: 'renard', p: 2, mot: 'Roux court en deuxième.' }, { c: 'pas', q: 'lapin', p: 1, mot: 'Flèche ne prend pas le départ.' }, { c: 'pas', q: 'lapin', p: 4, mot: 'Flèche ne finit pas la course.' }] }
  ].map(function (r) {
    return { t: 'ordre', forme: 'relais', places: ['1er', '2e', '3e', '4e'], indices: r.indices, bon: r.qui, cartes: r.qui.map(function (a) { return { id: a, img: a, mot: ANIMAUX[a] }; }),
      txt: 'Compose l’équipe du relais en suivant les indices.', aide: 'Relis chaque indice, un par un. Commence par ceux qui donnent une place.', savoir: 'Tous les indices sont respectés. Dans un relais, l’ordre des coureurs se décide en équipe.' };
  });
  M.indiceVrai = function (ind, ordre) {
    var p = function (q) { return ordre.indexOf(q) + 1; };
    return ind.c === 'place' ? p(ind.q) === ind.p : ind.c === 'pas' ? p(ind.q) !== ind.p : ind.c === 'juste' ? p(ind.b) === p(ind.a) + 1 : p(ind.a) < p(ind.b);
  };
  M.POOLS.corps = [
    Q('Pourquoi respire-t-on plus vite quand on court ?', 'poumons', [['Les muscles veulent plus d’oxygène', 1], ['Pour faire du bruit'], ['Parce qu’on a sommeil']], 'Les poumons prennent l’oxygène de l’air, et le sang le porte jusqu’aux muscles.'),
    Q('À quoi sert la transpiration ?', 'sueur', [['À rafraîchir le corps', 1], ['À se laver'], ['À courir plus vite']], 'Pendant l’effort, le corps chauffe. La sueur le refroidit en séchant sur la peau.'),
    Q('Tu as beaucoup transpiré. Que fais-tu ?', 'gourde', [['Je bois de l’eau', 1], ['Je bois un soda bien sucré'], ['Je ne bois rien du tout']], 'La sueur, c’est de l’eau qui s’en va. On la remplace en buvant de l’eau.'),
    Q('Que fait-on avant de courir très vite ?', 'baskets', [['On s’échauffe doucement', 1], ['On mange un gros gâteau'], ['On reste assis sans bouger']], 'L’échauffement prépare le cœur et les muscles. Ainsi, on risque moins de se blesser.'),
    Q('Qu’est-ce qui fait bouger tes jambes ?', 'muscle', [['Les muscles', 1], ['Les cheveux'], ['Les dents']], 'Les muscles se contractent et tirent sur les os : la jambe bouge.'),
    Q('Après un gros effort, de quoi le corps a-t-il besoin ?', 'lit', [['De repos et de sommeil', 1], ['D’un autre sprint tout de suite'], ['D’écrans toute la nuit']], 'Pendant le repos, les muscles se réparent et deviennent plus forts.'),
    Q('Après la course, ton cœur bat très vite. Et ensuite ?', 'coeur', [['Il ralentit peu à peu', 1], ['Il s’arrête'], ['Il bat toujours aussi vite']], 'Quand l’effort s’arrête, le cœur retrouve doucement son rythme de repos.')
  ];
  M.POOLS.esprit = [
    Q('Tu perds la course. Que fais-tu ?', 'tortue', [['Je félicite le gagnant', 1], ['Je boude dans mon coin'], ['Je dis qu’il a triché']], 'Perdre, ça arrive à tous les champions. On félicite, et on réessaiera.'),
    Q('Tu gagnes le match. Que fais-tu ?', 'lapin', [['Je serre la main des autres', 1], ['Je me moque des perdants'], ['Je pars sans dire un mot']], 'Un vrai champion reste gentil quand il gagne.'),
    Q('Un adversaire tombe pendant le match. Que fais-tu ?', 'ours', [['Je l’aide à se relever', 1], ['Je ris de lui'], ['Je fais comme si je n’avais rien vu']], 'Un adversaire n’est pas un ennemi : on prend soin les uns des autres.'),
    Q('L’arbitre siffle une faute contre toi. Que fais-tu ?', 'sifflet', [['J’accepte sa décision', 1], ['Je crie sur l’arbitre'], ['Je quitte le terrain en boudant']], 'L’arbitre fait respecter les règles. On le respecte, même quand on n’est pas d’accord.'),
    Q('Un copain de ton équipe rate son tir. Que fais-tu ?', 'souris', [['Je l’encourage', 1], ['Je le gronde'], ['Je ne lui passe plus le ballon']], 'Tout le monde rate parfois. Un mot gentil redonne du courage.'),
    Q('Le ballon est sorti, mais personne ne l’a vu, sauf toi. Que fais-tu ?', 'ballonFoot', [['Je le dis', 1], ['Je me tais pour gagner'], ['J’accuse un autre joueur']], 'Être honnête même quand personne ne regarde : c’est ça, le fair-play.'),
    Q('Un nouveau veut jouer avec vous. Que fais-tu ?', 'renard', [['Je lui fais une place dans l’équipe', 1], ['Je lui dis de partir'], ['Je ne lui passe jamais le ballon']], 'Le sport, c’est pour tout le monde. Plus on est nombreux, plus on s’amuse.'),
    Q('Tu joues très bien. Que fais-tu du ballon ?', 'ballonBasket', [['Je fais des passes aux autres', 1], ['Je le garde pour moi'], ['Je tire toujours tout seul']], 'On gagne ensemble : coopérer rend toute l’équipe plus forte.')
  ];
  M.POOLS.olymp = [
    Q('Voici les anneaux de notre stade. Et l’emblème des Jeux olympiques, combien a-t-il d’anneaux ?', 'anneaux', [['5', 1], ['3'], ['7']], 'Cinq anneaux, comme dans notre ronde. Ceux des Jeux olympiques sont entrelacés.'),
    Q('Que représentent les cinq anneaux des Jeux olympiques ?', 'anneaux', [['Les cinq continents réunis', 1], ['Les cinq meilleurs sports'], ['Les cinq doigts de la main']], 'Les anneaux se tiennent : les sportifs du monde entier se retrouvent aux Jeux.'),
    Q('Tous les combien les Jeux olympiques d’été ont-ils lieu ?', 'chrono', [['Tous les 4 ans', 1], ['Tous les ans'], ['Tous les 10 ans']], 'Il faut attendre 4 ans entre deux Jeux d’été. Les sportifs s’y préparent longtemps.'),
    Q('Dans quel pays les Jeux sont-ils nés, il y a très longtemps ?', 'coupe', [['En Grèce', 1], ['En Chine'], ['Au Brésil']], 'Les premiers Jeux avaient lieu à Olympie, en Grèce, il y a plus de 2 500 ans.'),
    Q('Que porte-t-on en relais jusqu’à la ville des Jeux ?', 'torche', [['La flamme olympique', 1], ['Le ballon du match'], ['La coupe du vainqueur']], 'La flamme voyage de main en main, puis elle brûle dans un grand chaudron pendant tous les Jeux.'),
    Q('Quelle médaille reçoit le deuxième ?', 'podium', ['argent*', 'or', 'bronze'], 'L’or pour le premier, l’argent pour le deuxième, le bronze pour le troisième.'),
    Q('La devise des Jeux dit : « Plus vite, plus haut, plus fort… »', 'torche', [['Ensemble', 1], ['Tout seul'], ['Que les autres']], '« Plus vite, plus haut, plus fort, ensemble » : on progresse mieux à plusieurs.'),
    Q('Laquelle est une valeur olympique ?', 'main', [['Le respect', 1], ['La triche'], ['La moquerie']], 'Les trois valeurs olympiques sont l’excellence, l’amitié et le respect.')
  ];
  M.VALEURS = { oui: ['L’amitié', 'Le respect', 'Faire de son mieux', 'Jouer franc jeu'], non: ['Tricher', 'Se moquer', 'Être mauvais perdant', 'Insulter l’arbitre'] };
  M.GEN.valeurs = function (rnd) {
    var c = tire(M.VALEURS.oui, 3, rnd).map(function (x) { return { mot: x, bac: 'oui' }; }).concat(tire(M.VALEURS.non, 3, rnd).map(function (x) { return { mot: x, bac: 'non' }; }));
    return { t: 'tri', bacs: [{ id: 'oui', mot: 'Esprit des Jeux', img: 'oui' }, { id: 'non', mot: 'Pas l’esprit des Jeux', img: 'non' }], cartes: c,
      txt: 'Est-ce dans l’esprit des Jeux ? Range chaque carte.', aide: 'Demande-toi : est-ce que cela rend le sport plus beau pour tout le monde ?', savoir: 'L’excellence, l’amitié et le respect : voilà l’esprit des Jeux.' };
  };
  M.SAISONS = { ete: [['lunettes', 'La natation'], ['velo', 'Le cyclisme'], ['judo', 'Le judo'], ['arc', 'Le tir à l’arc'], ['voilier', 'La voile'], ['ballonBasket', 'Le basket'], ['haie', 'L’athlétisme'], ['epee', 'L’escrime'], ['ruban', 'La gymnastique'], ['raquette', 'Le tennis']],
    hiver: [['ski', 'Le ski'], ['patin', 'Le patinage'], ['luge', 'La luge'], ['crosse', 'Le hockey sur glace'], ['surf', 'Le snowboard'], ['pierre', 'Le curling']] };
  M.GEN.saisons = function (rnd, sp, vus) {
    var deja = vus.sportsVus || (vus.sportsVus = {}), libre = function (t) { var l = t.filter(function (x) { return !deja[x[0]]; }); return l.length >= 3 ? l : t; };
    var c = tire(libre(M.SAISONS.ete), 3, rnd).map(function (x) { return { img: x[0], mot: x[1], bac: 'ete' }; }).concat(tire(libre(M.SAISONS.hiver), 3, rnd).map(function (x) { return { img: x[0], mot: x[1], bac: 'hiver' }; }));
    c.forEach(function (x) { deja[x.img] = 1; });
    return { t: 'tri', bacs: [{ id: 'ete', mot: 'Jeux d’été', img: 'soleil' }, { id: 'hiver', mot: 'Jeux d’hiver', img: 'flocon' }], cartes: c,
      txt: 'Jeux d’été ou Jeux d’hiver ? Range chaque sport.', aide: 'Aux Jeux d’hiver, tous les sports se pratiquent sur la neige ou sur la glace.', savoir: 'Neige et glace pour les Jeux d’hiver. Les autres sports olympiques sont aux Jeux d’été.' };
  };
  M.POOLS.saisons = [
    Q('Sur quoi se pratiquent tous les sports des Jeux d’hiver ?', 'flocon', [['Sur la neige ou la glace', 1], ['Sur le sable'], ['Sur l’herbe']], 'Ski, luge, patinage, hockey : aux Jeux d’hiver, ça glisse !'),
    Q('Au hockey sur glace, que pousse-t-on avec la crosse ?', 'crosse', [['Un palet', 1], ['Un ballon'], ['Un volant']], 'Le palet est un petit disque noir et dur. Il file sur la glace.'),
    Q('Les Jeux d’été et les Jeux d’hiver ont-ils lieu la même année ?', 'soleil', [['Non, il y a 2 ans d’écart', 1], ['Oui, toujours'], ['Non, il y a 10 ans d’écart']], 'Tous les 2 ans, il y a des Jeux : une fois ceux d’été, une fois ceux d’hiver.'),
    Q('Au biathlon, on fait du ski de fond et…', 'ski', [['Du tir à la carabine', 1], ['Du vélo'], ['De la natation']], 'Le biathlon mêle deux sports : skier vite, puis viser calmement.'),
    Q('Quel sport d’été se pratique dans l’eau ?', 'soleil', ['lunettes*', 'velo', 'arc'], 'La natation ! Il y a aussi le plongeon, le water-polo et la natation artistique.')
  ];
  M.POOLS.para = [
    Q('Qui participe aux Jeux paralympiques ?', 'or', [['Des sportifs qui ont un handicap', 1], ['Des sportifs débutants'], ['Seulement des enfants']], 'Ce sont de très grands champions. Ils s’entraînent autant que tous les autres.'),
    Q('Ce coureur ne voit pas. Qui court à côté de lui ?', { s: 'guide' }, [['Son guide, relié à lui par un lien', 1], ['Son adversaire'], ['L’arbitre']], 'Le guide court au même rythme et lui décrit la piste. Ils gagnent à deux !'),
    Q('Au cécifoot, seul le gardien voit. Comment les autres trouvent-ils le ballon ?', 'ballonGrelots', [['Il fait du bruit : il a des grelots', 1], ['Il brille très fort'], ['Il sent bon']], 'Le ballon sonne en roulant. Le public reste silencieux pour qu’on l’entende.'),
    Q('À quoi sert ce fauteuil à trois roues ?', 'fauteuil', [['À faire la course très vite', 1], ['À se reposer'], ['À porter les sacs']], 'Les athlètes le font avancer à la force des bras. Ils filent sur la piste !'),
    Q('Cette lame remplace une jambe. Elle sert à…', 'lame', [['Courir et sauter', 1], ['Nager sous l’eau'], ['Glisser sur la glace']], 'La lame plie comme un ressort et renvoie l’énergie à chaque foulée.'),
    Q('Quand ont lieu les Jeux paralympiques ?', 'torche', [['Juste après les Jeux olympiques', 1], ['Dix ans après'], ['Jamais la même année']], 'Ils commencent deux ou trois semaines après, dans la même ville et souvent dans les mêmes stades.'),
    Q('Au basket en fauteuil, où est le panier ?', 'ballonBasket', [['À la même hauteur que d’habitude', 1], ['Posé par terre'], ['Deux fois plus bas']], 'Même terrain, même panier, et pourtant on tire assis dans un fauteuil. Quelle adresse !')
  ];

  /* ───────── les épreuves ───────── */
  function mission(age, id, nom, ico, teinte, retenir, manches) { M.MISSIONS[age].push({ id: id, nom: nom, ico: ico, teinte: teinte, retenir: retenir, manches: manches }); }
  var p = function (nom) { return { pioche: nom }; };
  function moment(mode, zone, duree, txt, savoir) { return { t: 'moment', mode: mode, zone: zone, duree: duree, txt: txt, savoir: savoir }; }
  function lancer(cible, tol, periode, decor, txt, savoir) { return { t: 'lancer', cible: cible, tol: tol, periode: periode, decor: decor, txt: txt, savoir: savoir }; }

  mission(4, 'materiel', 'Le bon matériel', 'raquette', '#ffb74d', 'chaque sport a son matériel : un ballon, une raquette, un casque…', [p('materiel'), p('materiel'), p('materiel'), p('materiel'), p('materiel')]);
  mission(4, 'saut', 'Le grand saut', 'grenouille', '#81c784', 'pour sauter loin ou haut, on prend son élan et on saute au bon moment.', [
    moment('longueur', 0.3, 3600, 'Saute loin ! Appuie quand Bondi arrive sur la planche blanche.', 'Quel bond ! Bondi a sauté loin, jusque dans le sable.'),
    moment('hauteur', 0.3, 3600, 'Saute haut ! Appuie quand Bondi arrive sur la marque verte.', 'Bondi passe par-dessus la barre. Elle a sauté haut !'),
    moment('longueur', 0.24, 3000, 'Encore un saut en longueur. Appuie quand Bondi est sur la planche blanche.', 'Encore plus loin ! Sauter loin, c’est sauter en longueur.'),
    moment('hauteur', 0.24, 3000, 'La barre est montée ! Appuie quand Bondi est sur la marque verte.', 'La barre n’a pas bougé. Sauter haut, c’est sauter en hauteur.')]);
  mission(4, 'podium', 'Le podium', 'podium', '#ffd54f', 'le premier monte tout en haut du podium, puis le deuxième, puis le troisième.', [
    { gen: 'arrivee', q: 'premier' }, { gen: 'arrivee', q: 'dernier' }, { gen: 'podium' }, { gen: 'arrivee', q: 'deuxieme' }, { gen: 'podium' }]);
  mission(4, 'cible', 'Dans la cible', 'cible', '#e57373', 'pour lancer loin, on lance fort. Pour lancer près, on lance doucement.', [
    lancer(0.5, 0.2, 3200, 'cible', 'Lance la balle dans la cible. Appuie quand la flèche est dans le vert.', 'En plein dans la cible !'),
    lancer(0.22, 0.18, 3200, 'seau', 'Le seau est tout près : lance doucement. Appuie dans le vert.', 'Tout doux : la balle tombe dans le seau.'),
    lancer(0.82, 0.16, 3000, 'cible', 'La cible est loin : lance fort ! Appuie dans le vert.', 'Quel lancer ! Loin et fort.'),
    lancer(0.6, 0.15, 3200, 'seau', 'Encore un seau. Ni trop fort, ni trop doucement : vise le vert.', 'Juste ce qu’il fallait. Tu sais doser ton lancer !')]);
  mission(4, 'vitesse', 'Vite ou lentement', 'lapin', '#64b5f6', 'on court vite pour gagner la course, et on avance lentement sur la poutre.', [
    { gen: 'course', q: 'vite' },
    { t: 'sprint', mode: 'vite', pas: 10, txt: 'À toi de courir vite ! Appuie vite, vite, vite sur le bouton.', savoir: 'Bondi a couru vite, vite, vite !' },
    { gen: 'course', q: 'lent' },
    { t: 'sprint', mode: 'lent', pas: 6, txt: 'Sur la poutre, on avance lentement. Appuie doucement, sans te presser.', aide: 'Oh, ça tangue ! Plus lentement : attends un peu entre deux pas.', savoir: 'Tout doucement, sans tomber. Bondi a traversé lentement.' },
    { t: 'sprint', mode: 'vite', pas: 14, txt: 'La dernière course ! Appuie vite, vite, vite.', savoir: 'Quelle fusée ! Courir vite, ça fait battre le cœur.' }]);
  mission(4, 'parcours', 'Le parcours', 'plot', '#4db6ac', 'on peut passer dessus, dessous, autour ou entre les obstacles.', [
    { un: [P[0], P[3]] }, { un: [P[1], P[4]] }, { un: [P[5], P[2]] }, { un: [P[7], P[8]] }, P[6]]);
  mission(4, 'echauffement', 'L’échauffement', 'gSaut', '#ba68c8', 'avant le sport, on s’échauffe : on réveille doucement tout son corps.', [
    { gen: 'suite', n: 2 }, { gen: 'suite', n: 3 }, { gen: 'suite', n: 3 }, { gen: 'suite', n: 4 }]);
  mission(4, 'pret', 'Prêt à partir', 'baskets', '#ff8a65', 'pour le sport, il faut une tenue, des baskets bien lacées et une gourde d’eau.', [
    Q('Quelles chaussures mets-tu pour courir ?', null, ['baskets*', 'bottes', 'chaussons'], 'Les baskets tiennent bien le pied : parfaites pour courir.'),
    { gen: 'sac' },
    { t: 'lacets', txt: 'Lace ta chaussure. Touche le trou qui brille, l’un après l’autre.', aide: 'Pas celui-là. Touche le trou qui brille.', savoir: 'Les lacets sont bien serrés. Tu ne marcheras pas dessus !' },
    Q('Que mets-tu pour faire du sport ?', null, ['tenue*', 'manteau', 'chaussons'], 'Un short et un maillot : on bouge bien et on n’a pas trop chaud.'),
    Q('Tu as couru, tu as soif. Que bois-tu ?', null, ['gourde*', 'soda', 'gateau'], 'De l’eau ! C’est la meilleure boisson quand on fait du sport.')]);
  mission(4, 'finale', 'La grande finale', 'coupe', '#f06292', 'on fait de son mieux, on s’amuse, et on dit bravo à tout le monde.', [
    { t: 'depart', txt: 'À vos marques… Attends le feu vert, puis appuie pour partir !', aide: 'Trop tôt ! Le feu est encore rouge. Attends le vert.', savoir: 'Bien parti, juste au signal !' },
    { t: 'sprint', mode: 'vite', pas: 14, txt: 'Cours jusqu’à la ligne d’arrivée ! Appuie vite, vite, vite.', savoir: 'Bondi passe la ligne d’arrivée !' },
    moment('longueur', 0.24, 3200, 'Et maintenant, le saut ! Appuie quand Bondi est sur la planche blanche.', 'Un saut de championne !'),
    lancer(0.7, 0.15, 3200, 'cible', 'Le dernier lancer. Appuie quand la flèche est dans le vert.', 'Dans la cible ! Les olympiades sont finies.'),
    { gen: 'podium' }]);

  mission(7, 'chrono', 'Le chronomètre', 'chrono', '#64b5f6', 'à la course, le plus petit temps gagne. Après la virgule, ce sont les dixièmes de seconde.', [
    { t: 'chrono', duree: 4.6, tol: 0.6, txt: 'Tu es le chronométreur. Arrête le chrono quand Flèche passe la ligne d’arrivée.', savoir: 'Le chronomètre mesure le temps en secondes, et même en dixièmes de seconde.' },
    { gen: 'tempsMin' }, { gen: 'tempsOrdre', n: 3 }, { gen: 'tempsEcart' }, { gen: 'tempsOrdre', n: 4 }]);
  mission(7, 'arbitre', 'L’arbitre', 'sifflet', '#ffb74d', 'les règles sont les mêmes pour tous. L’arbitre les fait respecter, et on respecte l’arbitre.', [
    { t: 'depart', txt: 'Pas de faux départ ! Attends que le feu passe au vert, puis pars.', aide: 'Faux départ ! Le feu était encore rouge. On recommence.', savoir: 'Partir avant le signal, c’est un faux départ. Toi, tu es parti au bon moment.' },
    p('arbitre'), p('arbitre'), p('arbitre'), p('arbitre'), p('arbitre')]);
  mission(7, 'mesures', 'Sauts et lancers', 'baskets', '#81c784', 'au saut et au lancer, la plus grande mesure gagne. Un dixième de mètre, c’est 10 cm.', [
    moment('longueur', 0.17, 2400, 'Saut en longueur ! Appuie quand Bondi est sur la planche, sans mordre.', 'Beau saut ! Maintenant, il faut le mesurer.'),
    { gen: 'regleLire' }, { gen: 'regleLire' }, { gen: 'longOrdre', n: 4 }, { gen: 'longEcart' }]);
  mission(7, 'esprit', 'L’esprit sportif', 'main', '#f06292', 'on fait de son mieux, on respecte les autres, et on sait perdre comme on sait gagner.', [p('esprit'), p('esprit'), p('esprit'), p('esprit'), p('esprit')]);
  mission(7, 'relais', 'Le relais', 'temoin', '#ffd54f', 'un relais se gagne en équipe : le bon ordre, et le témoin donné dans la zone de passage.', [
    p('relaisRegles'), p('relais'),
    moment('relais', 0.2, 2600, 'Passe le témoin ! Appuie quand Roux est dans la zone jaune.', 'Le témoin est passé dans la zone, sans tomber. Bien joué !'),
    p('relais'),
    moment('relais', 0.15, 2100, 'Ils courent plus vite ! Appuie quand Roux est dans la zone jaune.', 'Un passage parfait, en pleine course.')]);
  mission(7, 'medailles', 'Le tableau des médailles', 'or', '#ffca28', 'au classement, on compte d’abord l’or, puis l’argent, puis le bronze.', [
    { gen: 'medailles', q: 'plusOr' }, { gen: 'medailles', q: 'total' }, { gen: 'medailles', q: 'colonne' }, { gen: 'medailles', q: 'trou' }, { gen: 'medailles', q: 'classement' }]);
  mission(7, 'corps', 'Le corps à l’effort', 'coeur', '#e57373', 'pendant l’effort, le cœur et le souffle accélèrent. Ensuite, on boit et on se repose.', [
    { t: 'pouls', n: 4, de: 4, tempo: 950, txt: 'Bondi est au repos. Compte les battements de son cœur.', savoir: 'Au repos, le cœur bat tranquillement.' },
    { t: 'pouls', n: 7, de: 5, tempo: 430, txt: 'Bondi vient de courir. Compte encore les battements, dans le même temps.', savoir: 'Pendant l’effort, le cœur bat plus vite : il envoie plus de sang aux muscles.' },
    p('corps'), p('corps'), p('corps'),
    { t: 'ordre', places: ['1', '2', '3', '4'], bon: ['a', 'b', 'c', 'd'], cartes: [{ id: 'a', img: 'gSaut', mot: 'S’échauffer' }, { id: 'b', img: 'baskets', mot: 'Courir' }, { id: 'c', img: 'gourde', mot: 'Boire, s’étirer' }, { id: 'd', img: 'lit', mot: 'Se reposer' }],
      txt: 'Remets la séance de sport dans l’ordre.', aide: 'On prépare son corps avant l’effort, et on en prend soin après.', savoir: 'On s’échauffe, on fait son effort, on boit et on s’étire, puis on se repose.' }]);
  mission(7, 'saisons', 'Été ou hiver', 'flocon', '#4dd0e1', 'les Jeux d’hiver, c’est la neige et la glace. Les autres sports olympiques sont aux Jeux d’été.', [
    { gen: 'saisons' }, p('saisons'), p('saisons'), { gen: 'saisons' }, p('saisons')]);
  mission(7, 'anneaux', 'Anneaux et valeurs', 'anneaux', '#ba68c8', 'cinq anneaux pour cinq continents réunis, et trois valeurs : excellence, amitié, respect.', [
    p('olymp'), p('olymp'), p('olymp'), { gen: 'valeurs' }, p('olymp')]);
  mission(7, 'para', 'Les Jeux paralympiques', 'fauteuil', '#7986cb', 'aux Jeux paralympiques, de grands champions qui ont un handicap accomplissent des exploits.', [p('para'), p('para'), p('para'), p('para'), p('para')]);
  mission(7, 'finale', 'La grande finale', 'coupe', '#ff8a65', 'plus vite, plus haut, plus fort, ensemble : l’important est de faire de son mieux.', [
    { t: 'depart', txt: 'La finale commence. Attends le feu vert, puis pars !', aide: 'Faux départ ! Le feu était encore rouge. On recommence.', savoir: 'Un départ parfait, juste au signal.' },
    moment('relais', 0.14, 2000, 'Le relais final ! Appuie quand Roux est dans la zone jaune.', 'Le témoin est passé. Quelle équipe !'),
    { t: 'chrono', duree: 3.8, tol: 0.45, txt: 'Arrête le chrono quand Flèche passe la ligne d’arrivée.', savoir: 'Un bon chronométreur garde les yeux sur la ligne d’arrivée.' },
    lancer(0.75, 0.1, 2200, 'cible', 'Le lancer final. Appuie quand la flèche est dans le vert.', 'En plein dans le mille !'),
    { gen: 'medailles', q: 'classement' }]);

  typo(M.POOLS); typo(M.MISSIONS); typo(M.MOTS); typo(M.GESTES); typo(M.SAISONS); typo(M.VALEURS);

  /* ───────── rendre une manche jouable : tirer, fabriquer, mélanger ───────── */
  M.concret = function (sp, rnd, vus) {
    var d, pool, libres, i;
    vus = vus || {};
    if (sp.un) sp = sp.un[ent(rnd, 0, sp.un.length - 1)];
    if (sp.pioche) {
      pool = M.POOLS[sp.pioche]; vus[sp.pioche] = vus[sp.pioche] || [];
      libres = pool.map(function (x, k) { return k; }).filter(function (k) { return vus[sp.pioche].indexOf(k) < 0; });
      if (!libres.length) { vus[sp.pioche] = []; libres = pool.map(function (x, k) { return k; }); }
      i = libres[ent(rnd, 0, libres.length - 1)]; vus[sp.pioche].push(i); d = clone(pool[i]);
    } else if (sp.gen) d = typo(M.GEN[sp.gen](rnd, sp, vus));
    else d = clone(sp);
    if (d.t === 'choix') {
      d.rep = reponses(d.rep);
      d.rep.forEach(function (r) { if (!r.ok && !r.aide) r.aide = d.aide || typo(r.img ? r.mot + ' ? Ce n’est pas ça. Cherche encore !' : 'Pas tout à fait. Relis bien la question.'); });
      if (!d.fixe) d.rep = mele(d.rep, rnd);
    }
    if (d.t === 'tri') d.cartes = mele(d.cartes, rnd);
    if (d.t === 'ordre') { i = 0; do { d.cartes = mele(d.cartes, rnd); i++; } while (i < 20 && d.cartes.every(function (c, k) { return c.id === d.bon[k]; })); }
    return d;
  };
  M.reponses = reponses;

  if (typeof window !== 'undefined') window.Olympiades = M;
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})();
