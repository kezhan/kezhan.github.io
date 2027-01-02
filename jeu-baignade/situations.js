/* « L'eau sans danger » : cinq eaux, une main de cinq réflexes, quinze situations.
 * SÉCURITÉ : chaque consigne dite ici a sa ligne et sa source officielle dans outils-jeux/sources.md. On n'en ajoute aucune sans source. Jamais de défi à essayer dans l'eau, jamais d'exercice où l'on retient son souffle, jamais d'enfant en danger à l'image.
 * Une situation : { id, lieu (0 à 4 ; 5 : toutes les eaux), niv (jamais affiché), doigts (les réflexes de la main), titre, ico, init(n), scene(e), etapes, retenir, cartes: [[question, réponse]], methode, maison, jeux }
 *   poser(e, pièce, endroit, Z) : ce que fait une pièce posée ; elle rend un conseil si ce n'est pas là (la pièce revient, rien n'est perdu). outils(e) : les boutons. toucher : les parties du dessin que l'on touche.
 *   une étape : { dit, pari } (on dit ce qu'on croit, sans note), { dit, ouvre, si, oui } (on agit), ou { dit, choix, oui, non } (la première réponse est la bonne ; elles sont mélangées à l'écran). aussi : ce que la voix ajoute. */
(function (R) {
  'use strict';
  var N = typeof require !== 'undefined' && typeof window === 'undefined', D = R.Dessins || (N && require('./dessins.js')), P = R.Compte || (N && require('./compte.js'));
  var a = D.a, p = D.p, t = D.t, c = D.c, r = D.r, x = D.x, el = D.e, n1 = D.n, S1 = D.S1, S2 = D.S2, S3 = D.S3, V = {}, L = V.liste = [], PX = D.PEAUX;
  function point(q) { return /[.!?]( »)?$/.test(q) ? q : q + '.'; }
  function ico(k, z) { return function () { return D.objet(k, 0, 0, z || 1.250); }; }
  function mix(u, v, k) { return u + (v - u) * k; }
  function combien(l) { return l.filter(function (v) { return v; }).length; }
  function blanc(o) { return ' stroke="#fff" stroke-width="' + (o || 4) + '" paint-order="stroke" stroke-linejoin="round" fill="#2b2a4c"'; }
  function tiroir(y) { return r(6, y, 348, 296 - y, 14, 'rgba(255,250,236,.93)', S2); }
  V.LIEUX = [
    { id: 'bain', nom: 'La baignoire', dit: 'À la maison, dans le bain', ton: '#e8684a', x: 62, y: 100 },
    { id: 'piscine', nom: 'La piscine', dit: 'À la piscine', ton: '#2590c4', x: 166, y: 116 },
    { id: 'plage', nom: 'La plage', dit: 'Au bord de la mer', ton: '#d99a1c', x: 84, y: 222 },
    { id: 'lac', nom: 'Lac et rivière', dit: 'Au lac et à la rivière', ton: '#3a9a58', x: 292, y: 106 },
    { id: 'bateau', nom: 'Le bateau', dit: 'Sur un bateau', ton: '#7d5fc0', x: 272, y: 238 }
  ];
  // ceux que l'on retrouve partout : l'adulte qui regarde, et le nageur (un adulte) que l'on aide
  var ADULTE = { peau: PX[1], tif: '#3a2a24', coupe: 'chignon', haut: '#3dae68', bas: '#2f4a7a' }, NAGEUR = { peau: PX[3], tif: '#5a3a28', haut: '#7d5fc0' }, SAUVETEUR = { peau: PX[2], tif: '#2b2220', haut: '#ffd02e', bas: '#e2362b', chapeau: '#e2362b' };
  function avec(o, q) { var s = {}, k; for (k in o) s[k] = o[k]; for (k in q) s[k] = q[k]; return s; }

  /* ════════ TOUTES LES EAUX ════════ */
  var REFUS = [['oeil', 'Le pouce cherche des yeux qui restent sur toi.'], ['demande', 'L’index pose une question : cherche le point d’interrogation.'], ['endroit', 'Ce doigt choisit où aller : cherche le drapeau.'], ['petit', 'Ce doigt descend des marches : cherche l’escalier.'], ['appel', 'Le petit doigt parle aux secours : cherche le téléphone.']];
  var DEMANDE = ['Le pouce : un adulte me regarde, tout près. Quel dessin ?', 'L’index : je demande avant d’aller dans l’eau.', 'Le grand doigt : je choisis un endroit surveillé.', 'Le suivant : j’entre petit à petit.', 'Le petit doigt : un souci ? J’appelle.'];
  L.push({ id: 'main', lieu: 5, niv: 2, doigts: [0, 1, 2, 3, 4], titre: 'La main de l’eau', ico: ico('main', 1),
    init: function () { return { i: 0, l: P.melange([0, 1, 2, 3, 4]), o: {} }; },
    scene: function (e) {
      var l = D.DOIGTS, s = D.mer() + D.rides([[20, 200], [300, 190], [320, 30], [14, 60], [30, 100], [-60, 120], [420, 80], [-120, 40], [500, 180]]) + D.main(l.map(function (_, i) { return i < e.i; }), e.o.ranger && e.i < 5 ? e.i : -1);
      if (e.o.ranger && e.i < 5) s += l.map(function (q, i) { return D.zone('z' + i, 'Doigt ' + (i + 1), q.x - 32, q.y - 32, 64, 64); }).join('') + tiroir(229) + e.l.map(function (i, k) { return i < e.i ? '' : D.piece('p' + i, l[i].nom, 42 + k * 69, 262, c(0, 0, 26, l[i].ton, S2) + D.R[l[i].id](), 64, 60); }).join('');
      if (e.i >= 5) s += D.panneau(180, 268, 292, 'Cinq doigts, cinq réflexes', 0, 21);
      return s;
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1), k = +z.slice(1); if (k !== e.i) return 'Regarde le doigt qui brille : c’est lui qui attend.'; if (i !== e.i) return REFUS[e.i][1]; e.i++; Z.bruit('pose'); if (e.i < 5) Z.dire('Oui ! ' + DEMANDE[e.i], 'content'); },
    etapes: [{ dit: 'Le bain, la piscine, la mer, le lac, le bateau : combien de règles faut-il ?', pari: ['Beaucoup, tout change', 'Une seule main suffit'] },
      { dit: DEMANDE[0], ouvre: 'ranger', si: function (e) { return e.i >= 5; }, oui: 'Et voilà la main de l’eau !' },
      { dit: 'Où cette main sert-elle ?', choix: ['Partout où il y a de l’eau', 'Seulement à la mer'], oui: 'Oui : au bain, à la piscine, à la plage, au lac et en bateau.', non: 'Regarde la carte : il y a cinq eaux, et une seule main.' }],
    retenir: 'Cinq doigts, cinq réflexes : la même main pour toutes les eaux.',
    cartes: [['Et si je sais déjà nager ?', 'La main sert encore. Même un enfant qui sait nager a besoin d’un adulte qui le regarde.'], ['Pourquoi une main ?', 'C’est une idée de ce jeu, pour s’en souvenir. On a toujours sa main avec soi, même en maillot !']],
    methode: 'Au lieu de cinq listes, une seule qui sert partout : c’est plus court, et on s’en souvient.', maison: 'Avec un adulte : comptez les cinq réflexes sur vos doigts, chacun son tour.', jeux: [['jeu-maison', 'Les dangers de la maison']] });

  // le tri final : l'enfant se sert de la main tout seul, dans les cinq eaux
  var CAS = [['Au bain, papa sort de la pièce', 0, 'Qui te regarde, si papa sort ? C’est le pouce.'], ['À la plage, j’ai envie d’aller nager', 1, 'Avant d’y aller, on fait quelque chose : l’index.'], ['Le drapeau est rouge', 2, 'Un drapeau parle de l’endroit : le grand doigt.'], ['Il fait chaud, et l’eau est froide', 3, 'Froide ? On ne saute pas : on entre comment ?'], ['Quelqu’un n’arrive plus à revenir', 4, 'Il a besoin d’aide, vite : le petit doigt.'], ['L’adulte regarde son téléphone', 0, 'Ses yeux sont ailleurs. Quel doigt parle des yeux ?'], ['Sur le ponton, l’eau du lac me tente', 1, 'Tu en as envie : que fais-tu d’abord ?'], ['Cette rivière n’a pas de sauveteur', 2, 'Est-ce le bon endroit ? C’est le grand doigt.'], ['En bateau, un ami est tombé à l’eau', 4, 'Il lui faut des secours : le petit doigt.']];
  L.push({ id: 'seul', lieu: 5, niv: 7, doigts: [0, 1, 2, 3, 4], titre: 'À toi, sans aide', ico: function () { return a(0, 2, D.fiche(44, 34), 1, -8) + c(0, 2, 15, '#ffb629', S2) + x(0, 9, 20, '?'); },
    init: function (n) { var l = P.melange(CAS.map(function (_, i) { return i; })); if (n !== null && n < 6) l = l.filter(function (i) { return i < 5; }); return { l: l, i: 0, mis: [0, 0, 0, 0, 0], o: {} }; },
    scene: function (e) {
      var q = CAS[e.l[e.i]], s = D.mer() + D.rides([[20, 40], [300, 60], [320, 240], [14, 250], [-60, 120], [420, 80]]);
      s += D.DOIGTS.map(function (d, i) { var m = '', j, X = 4 + i * 71; for (j = 0; j < e.mis[i]; j++) m += c(X + 34 + (j - (e.mis[i] - 1) / 2) * 13, 286, 4.500, '#ffc445', S1); return D.zone('z' + i, d.nom, X, 176, 68, 120, r(X, 176, 68, 120, 16, 'url(#bPapier)', S2) + c(X + 34, 212, 25, d.ton, S2) + a(X + 34, 212, D.R[d.id](), 0.860) + x(X + 34, 262, 13.600, d.court) + m); }).join('');
      return s + (e.o.trier && q ? a(184, 92, D.fiche(250, 104, '#e9d9b4'), 1, 2) + D.piece('carte', q[0], 180, 86, D.fiche(250, 104) + D.ecrit(0, 0, 24, q[0], 20), 250, 104) : e.o.trier ? a(180, 86, D.fiche(110, 90, '#d3f3d6') + D.coche(0, 0, 1, 24)) : D.main([1, 1, 1, 1, 1], -1).replace(/^/, '<g transform="translate(76 2) scale(.58)">') + '</g>');
    },
    poser: function (e, q, z, Z) { var k = +z.slice(1), f = CAS[e.l[e.i]]; if (!f) return; if (f[1] !== k) return f[2]; e.mis[k]++; e.i++; Z.bruit('pose'); if (e.i < e.l.length) Z.dire('Oui ! Et là ? ' + point(CAS[e.l[e.i]][0]), 'content'); },
    etapes: [{ dit: 'Cette fois, pas d’aide. Crois-tu te souvenir des cinq doigts ?', pari: ['Tous les cinq', 'Presque tous'] },
      { dit: 'À quel doigt penses-tu ?', ouvre: 'trier', si: function (e) { return e.i >= e.l.length; }, oui: 'Tout est rangé, et tu l’as fait seul !', aussi: function (e) { return e.i < e.l.length ? point(CAS[e.l[e.i]][0]) : ''; } },
      { dit: 'Un étang que tu n’as jamais vu. Que fais-tu en arrivant ?', choix: ['Je repasse ma main, doigt par doigt', 'Je saute, je verrai bien'], oui: 'Oui ! L’endroit est nouveau, la main est la même.', non: 'L’endroit est nouveau. Mais tu as déjà une main qui sert partout.' }],
    retenir: 'Un endroit nouveau ? Je repasse ma main, doigt par doigt.',
    cartes: [['À quoi sert de ranger des idées ?', 'Devant un endroit inconnu, on ne part pas de zéro. On cherche à quoi il ressemble, puis on regarde ce qui change.'], ['Où cela sert-il encore ?', 'Partout : pour traverser une rue, faire son sac ou commencer un problème. Une petite liste courte, toujours la même, laisse la tête libre pour le reste.']],
    methode: 'Tu as regardé l’ensemble avant le détail : fais pareil dans un autre problème.', maison: 'Avec un adulte : avant la prochaine baignade, dis les cinq doigts à voix haute.', jeux: [['jeu-route', 'Et dans la rue, quels réflexes ?'], ['jeu-pompiers', 'Avec les pompiers']] });

  /* ════════ 1. LE BAIN ════════ */
  L.push({ id: 'bain', lieu: 0, niv: 2, doigts: [0], titre: 'Le téléphone sonne', ico: ico('bain'),
    init: function () { return { t: 0, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 790, 0, 'url(#bCarreau)'), i; for (i = -10; i < 16; i++) s += t('M' + i * 44 + '-300V226', 1.400, '#fff'); for (i = -6; i < 6; i++) s += t('M-700 ' + (i * 44 + 6) + 'H1060', 1.400, '#fff');
      s += r(-700, 226, 1760, 700, 0, '#d9b98c') + t('M-700 226H1060', 4, '#b98f5c') + r(18, 26, 62, 66, 8, '#bfeaf6', S2) + t('M49 26V92M18 58H80', 3, '#fff') + D.nuage(36, 46, 0.300);
      s += r(282, 44, 74, 184, 4, '#fff8e8', S2) + r(290, 54, 58, 164, 2, '#f7dfae', S1) + x(319, 78, 14, 'Couloir');
      // l'adulte, assis au bord du bain, puis la baignoire et l'enfant dans la mousse
      s += a(214, 214, el(0, 2, 30, 6, 'rgba(60,40,20,.2)') + r(-22, -30, 44, 8, 3, '#b77a45', S2) + t('M-16-22V0M16-22V0', 5, '#8a5a30')) + D.gens(214, 224, 1.450, avec(ADULTE, e.t ? { g: 'tend', ombre: 0, yeux: -2 } : { d: e.o.ranger ? 'tel' : 'bas', g: 'bas', ombre: 0, yeux: e.o.ranger ? 'bas' : -2 }));
      s += p('M22 134H190V150Q186 206 150 212H62Q26 206 22 150Z', '#fff', S3) + r(14, 126, 184, 14, 7, '#fff', S3) + t('M40 160Q44 188 60 196', 4, '#dfeaf2') + t('M60 212V228M152 212V228', 8) + t('M176 126V98Q176 88 166 88T156 98', 6) + t('M176 126V98Q176 88 166 88T156 98', 3, '#c9d3e0');
      s += '<g transform="translate(92 142) scale(1.150)"><clipPath id="hautBain"><rect x="-60" y="-120" width="130" height="106"/></clipPath><g clip-path="url(#hautBain)">' + D.gens(0, 34, 1, { peau: PX[1], haut: PX[1], coupe: 'boucles', ombre: 0, g: 'bas', d: 'bas', yeux: 2 }) + '</g></g>' + [[36, 128, 10], [54, 124, 12], [72, 129, 11], [90, 125, 12], [108, 129, 11], [126, 125, 12], [142, 129, 9]].map(function (q) { return c(q[0], q[1], q[2], '#f3fcff', S1) + c(q[0] - 3, q[1] - 3, 3, '#fff'); }).join('') + D.canard(150, 118);
      if (e.o.ranger) s += D.zone('main', 'Garder le téléphone à la main', 196, 60, 62, 62) + D.zone('panier', 'Le panier, hors de la pièce', 282, 150, 74, 74, a(-16, 0, p('M306 172H364L357 216H313Z', '#c98d52', S2) + t('M311 186H359M314 200H356M322 172L324 216M335 172V216M348 172L346 216', 2, '#8a5a30')) + (e.t ? a(319, 160, D.O.tel(), 0.700) : '')) + (e.t ? '' : D.piece('tel', 'Le téléphone', 262, 256, D.O.tel(), 70, 64));
      return s;
    },
    poser: function (e, q, z, Z) { if (z !== 'panier') return 'Les yeux sur le téléphone ne sont plus sur le bain. Pose-le ailleurs.'; e.t = 1; Z.bruit('pose'); },
    etapes: [{ dit: 'L’eau est tiède, la mousse est prête. Qui reste avec l’enfant ?', pari: ['Un adulte', 'Son canard'] },
      { dit: 'Dring ! Où mettre le téléphone de l’adulte pendant le bain ?', ouvre: 'ranger', si: function (e) { return e.t > 0; }, oui: 'Parfait : il rappellera plus tard.' },
      { dit: 'Oh, la serviette est restée dans la chambre !', choix: ['On sort du bain, et on y va ensemble', 'L’adulte y va seul, une minute'], oui: 'Oui ! Jamais seul dans le bain, même quelques secondes.', non: 'Une minute, c’est déjà trop long. L’adulte ne laisse jamais un petit seul dans le bain.' },
      { dit: 'À partir de quelle hauteur d’eau un adulte doit-il rester ?', choix: ['Dès qu’il y a un peu d’eau', 'Quand la baignoire est pleine'], oui: 'Oui : même vingt centimètres d’eau, c’est assez pour qu’il y ait un danger.', non: 'Même vingt centimètres d’eau peuvent être dangereux pour un petit.' }],
    retenir: 'Au bain aussi, un adulte reste tout près, sans téléphone.',
    cartes: [['Et si le petit a un siège de bain ?', 'L’adulte reste quand même. Un siège de bain aide à se tenir assis, mais ce n’est pas un objet de sécurité.'], ['Pourquoi ne pas attendre un cri ?', 'Parce qu’un petit en danger dans l’eau ne fait souvent aucun bruit. On ne peut pas écouter de loin : il faut regarder.']],
    methode: 'Prépare tout avant : serviette, pyjama, jouets. Personne n’a plus à partir.', maison: 'Avec un adulte : avant le bain, posez ensemble la serviette, le pyjama et le téléphone.', jeux: [['jeu-maison', 'La maison des grands'], ['jeu-sante', 'Prends soin de ton corps']] });

  L.push({ id: 'flotte', lieu: 0, niv: 4, doigts: [], titre: 'Pourquoi ça flotte ?', ico: ico('barque'),
    init: function () { return { vus: [0, 0], ou: -1, k: 0, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 760, 0, '#ffe9c7') + r(-700, 200, 1760, 760, 0, 'url(#bBois)') + t('M-700 200H1060', 4, '#8a5a30') + r(34, 24, 70, 62, 8, '#bfeaf6', S2) + t('M69 24V86M34 55H104', 3, '#fff') + D.arbre(330, 200, 1.100) + r(314, 184, 34, 24, 4, '#e8684a', S2);
      var Y0 = 118, y, q = e.ou, f = q === 1, k = e.k, pousse = 0;
      if (q >= 0) { y = f ? mix(52, Y0 + 1, Math.min(1, k * 2)) + (k > 0.5 && k < 1 ? Math.sin(k * 24) * 3 * (1 - k) : 0) : mix(52, 188, k * k); pousse = Math.max(0, Math.min(1, (y - 96) / 30)) * (f ? 9 : 5); }
      s += el(170, 212, 126, 10, 'rgba(60,30,10,.25)') + p('M52 ' + n1(Y0 - pousse) + 'H288L270 206H70Z', 'url(#bMerV)', ' opacity=".9"') + D.rides([[84, Y0 - pousse + 6], [150, Y0 - pousse + 9], [220, Y0 - pousse + 6]]);
      if (q >= 0) s += a(170, y, D.O[f ? 'barque' : 'boule'](), 1.500);
      s += p('M44 84L66 212H274L296 84', 'rgba(255,255,255,.18)', S3) + t('M58 96L72 190', 5, '#fff', ' opacity=".7"') + t('M284 118H296M282 118L292 118', 2);
      if (e.o.essai) s += D.zone('eau', 'La bassine', 60, 60, 220, 140) + tiroir(226) + [0, 1].map(function (i) { return e.vus[i] ? a(110 + i * 140, 260, D.O[i ? 'barque' : 'boule']() + D.coche(26, -14, i, 9), 1.100) : D.piece('p' + i, i ? 'La même pâte, en barque' : 'La pâte à modeler, en boule', 110 + i * 140, 260, a(0, 0, D.O[i ? 'barque' : 'boule'](), 1.250), 90, 62); }).join('');
      return s;
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1); e.ou = i; e.k = 0; Z.anime(1700, function (k) { e.k = k; if (k >= 1) e.vus[i] = 1; }); },
    etapes: [{ dit: 'Même pâte à modeler, même poids. En boule ou en barque : qui flotte ?', pari: ['La boule', 'La barque', 'Les deux'] },
      { dit: 'Essaie ! Pose-les dans la bassine, l’une après l’autre.', ouvre: 'essai', si: function (e) { return combien(e.vus) === 2; }, oui: 'La boule coule, la barque flotte !' },
      { dit: 'C’est la même pâte. Qu’est-ce qui a changé ?', choix: ['La barque pousse plus d’eau', 'La barque est plus légère'], oui: 'Oui ! Plus on pousse d’eau, plus l’eau nous pousse vers le haut.', non: 'Le poids est le même. Regarde plutôt la place qu’elle prend dans l’eau.' },
      { dit: '« Eurêka ! » On dit qu’Archimède l’a crié dans son bain. Est-ce sûr ?', choix: ['Non, c’est une légende', 'Oui, il y avait un témoin'], oui: 'Oui, une légende, racontée bien après lui. Mais ses deux livres sur ce qui flotte existent vraiment.', non: 'Lui-même n’en parle pas. L’histoire a été écrite bien après sa mort.' }],
    retenir: 'L’eau pousse vers le haut : on flotte mieux en prenant de la place.',
    cartes: [['Et moi, est-ce que je flotte ?', 'L’eau te porte beaucoup, surtout bien étalé sur le dos. Cela s’apprend dans l’eau, avec un maître-nageur.'], ['Un bateau en fer, comment fait-il ?', 'Comme la barque en pâte : il est creux. Il pousse beaucoup d’eau, et l’eau le porte.']],
    methode: 'Change une seule chose, la forme, et garde le reste pareil : tu sauras d’où vient l’effet.', maison: 'Avec un adulte : dans une bassine, essayez une boule de pâte à modeler, une barque, une cuillère, un bouchon. Videz-la après.', jeux: [['jeu-matiere', 'Ce qui flotte, ce qui coule'], ['cartes', 'Archimède et les autres']] });

  /* ════════ 2. LA PISCINE ════════ */
  function carrelage() { return r(-700, -560, 1760, 1500, 0, '#f1e4c8') + [-3, -2, -1, 0, 1, 2, 3, 4, 5].map(function (i) { return t('M' + i * 90 + '-300V700M-700 ' + i * 90 + 'H1060', 1.600, '#e2d0a8'); }).join(''); }
  // le bassin vu de côté, avec quatre marches ; d : la marche où sont les pieds (0 : au bord)
  L.push({ id: 'petit', lieu: 1, niv: 3, doigts: [3], titre: 'Petit à petit', ico: ico('marches'),
    init: function () { return { m: [0, 0, 0], d: 0, k: 1, o: {} }; },
    scene: function (e) {
      var i, s = r(-700, -560, 1760, 1500, 0, 'url(#bCiel)') + D.soleil(40, 40) + D.nuage(300, 34, 0.800) + p('M-700 130Q100 100 500 128T1060 120V300H-700Z', 'url(#bPre)') + D.arbre(330, 136, 1) + D.arbre(20, 134, 0.800);
      if (e.o.eau && !e.o.marche) {      // de tout près : la nuque, les bras, le ventre
        s = r(-700, -560, 1760, 1500, 0, '#8fdcec') + D.rides([[10, 40, 1.500], [300, 60, 1.500], [280, 200, 1.500], [20, 190, 1.500], [-100, 100, 2], [420, 140, 2]]) + D.gens(180, 356, 3.050, { peau: PX[0], haut: PX[0], bas: '#e9573e', tif: '#6b4326', coupe: 'court', ombre: 0, nu: 1, g: 'bas', d: 'bas' });
        s += r(-700, 226, 1760, 700, 0, '#8fdcec') + [[216, 122, 'La nuque'], [118, 178, 'Les bras'], [180, 184, 'Le ventre']].map(function (q, i) { return D.zone('z' + i, q[2], q[0] - 28, q[1] - 26, 56, 52, e.m[i] ? a(q[0] - 9, q[1], D.O.goutte(), 0.620) + a(q[0] + 10, q[1] + 8, D.O.goutte(), 0.440) : c(q[0], q[1], 21, '#fff', ' fill-opacity=".55" stroke="#2590c4" stroke-width="3" stroke-dasharray="6 5"')); }).join('') + x(290, 128, 17, 'Nuque', blanc()) + x(56, 178, 17, 'Bras', blanc()) + x(262, 208, 17, 'Ventre', blanc());
        return s + (combien(e.m) < 3 ? tiroir(230) + D.piece('g', 'Un peu d’eau', 180, 263, D.O.goutte(), 76, 60) : '');
      }
      var X = 74 + e.d * 38 + (e.k < 1 ? (e.k - 1) * 38 : 0), Y = 158 + Math.max(0, e.d - 1 + e.k) * 24 - (e.d ? 0 : 0);
      s += D.gens(292, 262, 1.250, avec(ADULTE, { g: 'tend', ombre: 0, yeux: -2, haut: '#2f8f5a' })) + D.gens(X, e.d ? Y : 158, 0.920, { peau: PX[0], haut: PX[0], bas: '#e9573e', tif: '#6b4326', nu: 1, ombre: 0, d: e.d ? 'tend' : 'bas', yeux: 1 });
      s += p('M104 176H1060V900H-700V640H104Z', 'url(#bMerV)', ' opacity=".62"') + D.rides([[126, 178], [200, 180], [258, 178], [330, 180], [420, 178]], '#fff', 2.600);
      s += p('M-700 160H92V184H130V208H168V232H206V256H1060V900H-700Z', '#f4ead2', S2); for (i = 0; i < 5; i++) s += t('M' + (-80 + i * 40) + ' 178H' + (-56 + i * 40), 3, '#dcc79a'); s += t('M108 164V118Q108 108 118 108T128 118V186', 6) + t('M108 164V118Q108 108 118 108T128 118V186', 3, '#c9d3e0');
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.m[i]) return 'C’est déjà mouillé. Cherche un autre rond.'; e.m[i] = 1; Z.bruit('pose'); },
    outils: function (e) { return e.o.marche && e.d < 4 ? [{ nom: 'Une marche de plus', cl: 'un', f: function (e, Z) { e.d++; Z.anime(700, function (k) { e.k = k; }); } }] : []; },
    etapes: [{ dit: 'Il fait très chaud, et l’eau est fraîche. Comment y aller ?', pari: ['Je saute d’un coup', 'J’entre petit à petit'] },
      { dit: 'D’abord, un peu d’eau sur la nuque, les bras et le ventre.', ouvre: 'eau', si: function (e) { return combien(e.m) === 3; }, oui: 'Brr, puis ça va mieux !' },
      { dit: 'L’adulte est déjà dans l’eau. Descends, une marche à la fois.', ouvre: 'marche', si: function (e) { return e.d >= 4 && e.k >= 1; }, oui: 'Tu y es, tout doucement.' },
      { dit: 'Pourquoi ne pas sauter d’un coup dans l’eau froide ?', choix: ['Le corps est surpris par le froid', 'Cela use le maillot'], oui: 'Oui : c’est le choc du froid, et il peut faire faire un malaise.', non: 'Pense à ton corps : il a chaud, et soudain tout est froid.' },
      { dit: 'L’air à 20 degrés est doux. Et l’eau à 20 degrés ?', choix: ['Elle paraît bien plus froide', 'C’est pareil'], oui: 'Oui ! L’eau prend la chaleur du corps environ vingt-cinq fois plus vite que l’air.', non: 'Souviens-toi du bain qui refroidit : l’eau prend vite ta chaleur.' }],
    retenir: 'Je mouille la nuque, les bras, le ventre, puis j’entre petit à petit.',
    cartes: [['Pourquoi frissonne-t-on ?', 'Tes muscles bougent tout seuls pour fabriquer de la chaleur. C’est un message : il est temps de sortir et de se sécher.'], ['Peut-on pousser un ami dans l’eau ?', 'Jamais. Les Sauveteurs en Mer le disent : on ne jette personne à l’eau. Le froid surprendrait son corps d’un coup.']],
    methode: 'Un grand pas fait peur ? Coupe-le en petites marches.', maison: 'Avec un adulte : au robinet, passez une main sous l’eau fraîche. Compare avec l’autre main, dans l’air.', jeux: [['jeu-corps', 'Comment ton corps marche'], ['jeu-experiences', 'Le chaud et le froid, en vrai']] });

  L.push({ id: 'etoile', lieu: 1, niv: 4, doigts: [0, 4], titre: 'L’étoile sur le dos', ico: function () { return D.objet('flotte', 0, -5, 1.020); },
    init: function () { return { b: 0, j: 0, v: 0, r: 0, k: 0, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 1500, 0, 'url(#bBassin)') + D.rides([[20, 40, 1.300], [280, 30, 1.300], [16, 250, 1.300], [300, 262, 1.300], [-80, 120, 2], [420, 200, 2], [-140, 260, 2], [460, 60, 2]]), q = e.o.souffle, z = q ? 0.500 + 0.500 * Math.sin(Math.PI * e.k) : 0, X = q ? 88 : 180;
      s += r(-700, -560, 1760, 562, 0, '#f1e4c8') + t('M-700 3H1060', 5, '#d3bd8c');
      s += [1, 2].map(function (i) { return el(X, 158, (56 + 26 * e.b) + i * 15, 84 + i * 14, 'none', ' stroke="#fff" stroke-width="2.4" opacity="' + (0.500 - i * 0.150) + '"'); }).join('') + D.etoile(X, 158, q ? 1.340 : 1.700, { b: e.b, j: e.j, peau: PX[3], haut: '#e9573e', tif: '#6b4326', coupe: 'long', yeux: e.v ? 0 : 'cote' });
      if (!q) s += a(306, 168, p('M-24 14Q-28-20 0-22T24 14Q12 26 0 26T-24 14Z', '#ffd02e', S2) + c(0, -14, 15, '#2b2220', S2) + c(0, -11, 9.500, '#3a2a24')) + D.membre('M284 160Q258 150 236 152', PX[2], 11) + x(304, 224, 16, 'Maître-nageur', blanc());
      else s += c(264, 150, 88, '#fff', ' fill-opacity=".28" stroke="#fff" stroke-width="3" stroke-dasharray="4 9"') + c(264, 150, 34 + 50 * z, 'url(#bAir)', S2) + D.ecrit(264, 150, 25, e.k <= 0 || e.k >= 1 ? 'Prêt ?' : e.k < 0.500 ? 'J’inspire' : 'Je souffle', 9) + [0, 1, 2].map(function (i) { return c(240 + i * 24, 262, 8, i < e.r ? '#ffc445' : '#fff', S2); }).join('');
      return s;
    },
    outils: function (e) {
      if (e.o.souffle) return e.r < 3 ? [{ nom: 'Respirer avec le cercle', cl: 'un', f: function (e, Z) { Z.anime(6400, function (k) { e.k = k; if (k >= 1) e.r++; }); } }] : [];
      return e.o.forme ? [['b', 'Ouvrir les bras'], ['j', 'Ouvrir les jambes'], ['v', 'Regarder le ciel']].filter(function (q) { return !e[q[0]]; }).map(function (q) { return { nom: q[1], f: function (e, Z) { if (q[0] === 'v') { e.v = 1; Z.bruit('pose'); } else Z.anime(700, function (k) { e[q[0]] = k; }); } }; }) : [];
    },
    etapes: [{ dit: 'Pour se reposer dans l’eau, quelle forme prendre ?', pari: ['Une étoile', 'Une boule'] },
      { dit: 'Aide-la à faire l’étoile. Le maître-nageur est tout près.', ouvre: 'forme', si: function (e) { return e.b >= 1 && e.j >= 1 && e.v >= 1; }, oui: 'Une belle étoile, le visage hors de l’eau.' },
      { dit: 'Assis au sec, respire trois fois avec le cercle. Doucement.', ouvre: 'souffle', si: function (e) { return e.r >= 3; }, oui: 'Tout est calme.' },
      { dit: 'À quoi sert l’étoile, si l’on est fatigué dans l’eau ?', choix: ['À respirer en attendant de l’aide', 'À aller plus vite'], oui: 'Oui : on se repose, on respire, on appelle.', non: 'L’étoile n’avance pas. Elle te porte.' },
      { dit: 'Où apprend-on à faire l’étoile pour de vrai ?', choix: ['Avec un maître-nageur', 'Tout seul, en cachette'], oui: 'Oui ! Ce jeu ne remplace pas une vraie leçon.', non: 'Dans l’eau, jamais tout seul. C’est le métier du maître-nageur.' }],
    retenir: 'Fatigué dans l’eau ? Sur le dos, en étoile, je respire et j’appelle.',
    cartes: [['Pourquoi sur le dos ?', 'Ton nez et ta bouche restent dans l’air : tu peux respirer et appeler. Et on te voit mieux.'], ['Depuis quand y a-t-il des maîtres-nageurs ?', 'Le métier naît en France il y a plus de deux cents ans. Depuis 1951, il faut un diplôme pour surveiller et sauver.']],
    methode: 'Quand on s’affole, on commence par ralentir : souffler doucement aide à réfléchir.', maison: 'Avec un adulte : sur un tapis, au sec, faites l’étoile et regardez le plafond en respirant.', jeux: [['jeu-emotions', 'Retrouver son calme'], ['jeu-corps', 'Comment on respire']] });

  var VEILLE = ['Ses yeux sont sur le téléphone. Cherche des yeux sur l’eau.', 'Il dort au soleil. Il ne voit pas le bassin.', 'Elle est trop loin. Si l’enfant glisse, elle arrive trop tard.'];
  L.push({ id: 'garde', lieu: 1, niv: 5, doigts: [0], titre: 'Qui regarde ?', ico: ico('badge'),
    init: function () { return { b: -1, o: {} }; },
    scene: function (e) {
      var s = carrelage() + r(-700, -560, 1760, 610, 0, 'url(#bPre)') + [-60, 6, 72, 138, 204, 270, 336, 402].map(function (X) { return r(X - 4, 18, 8, 42, 2, '#fff', S1); }).join('') + r(-700, 26, 1760, 7, 2, '#fff', S1) + r(-700, 44, 1760, 7, 2, '#fff', S1);
      s += r(92, 128, 176, 96, 18, '#fff', S2) + r(100, 136, 160, 80, 13, 'url(#bBassin)', S1) + D.rides([[116, 150], [210, 204], [220, 156]]) + D.tete(176, 188, 1.150, { peau: PX[0], tif: '#6b4326', haut: '#ffd02e' });
      s += D.gens(46, 172, 1.080, { peau: PX[0], haut: '#7d5fc0', bas: '#4a5680', d: 'tel', g: 'hanche', yeux: 'bas', tif: '#c08a3e', coupe: 'long' });
      s += a(304, 92, t('M-40 6V20M34 6V20', 4) + r(-48, 0, 96, 9, 4, '#3f8fd0', S2)) + '<g transform="translate(258 82) rotate(90) scale(.86)">' + D.gens(0, 0, 1, { peau: PX[2], haut: '#f2b233', bas: '#2f4a7a', yeux: 'ferme', ombre: 0 }) + '</g>' + x(334, 60, 17, 'z z z');
      s += D.gens(182, 62, 0.560, { peau: PX[3], haut: '#e9573e', coupe: 'boucles', yeux: 1 });
      s += D.gens(296, 226, 1.080, avec(ADULTE, { g: 'tend', yeux: -2.500 }));
      if (e.o.badge) s += [['Celui qui regarde son téléphone', 14, 58, 66, 116], ['Celui qui dort', 254, 56, 100, 56], ['Celle qui est loin', 150, 2, 64, 64], ['Celle qui est au bord', 262, 122, 70, 106]].map(function (q, i) { return D.zone('z' + i, q[0], q[1], q[2], q[3], q[4], e.b === i ? a(q[1] + q[3] / 2, q[2] + 58, D.O.badge(), 0.620) : ''); }).join('');
      if (e.o.badge && e.b < 0) s += tiroir(230) + D.piece('b', 'Le badge « Je regarde »', 96, 263, D.O.badge(), 76, 62) + x(228, 270, 20, '« Je regarde »');
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (i !== 3) return VEILLE[i]; e.b = 3; Z.bruit('pose'); },
    etapes: [{ dit: 'Quatre adultes autour du bassin. L’enfant est-il bien gardé ?', pari: ['Oui, ils sont quatre', 'Cela dépend'] },
      { dit: 'Donne le badge « Je regarde » à l’adulte qui garde vraiment.', ouvre: 'badge', si: function (e) { return e.b === 3; }, oui: 'Oui ! Tout près, les yeux sur l’eau.' },
      { dit: 'Quatre adultes, et pourtant un seul regarde. Que faire ?', choix: ['Dire tout haut qui regarde', 'Compter sur les autres'], oui: 'Oui : on choisit un adulte, et tout le monde le sait. Puis on se relaie.', non: 'Si chacun compte sur les autres, à la fin personne ne regarde.' },
      { dit: 'Il y a une barrière et un maître-nageur. L’adulte peut-il partir ?', choix: ['Non, il reste tout près', 'Oui, tout est prévu'], oui: 'Oui : tout cela aide, mais rien ne remplace l’adulte.', non: 'La barrière aide, le maître-nageur aussi. Mais ils ne remplacent pas ton adulte.' }],
    retenir: 'Un adulte choisi, tout près, sans téléphone : c’est lui qui regarde.',
    cartes: [['C’est quoi, « tout près » ?', 'Pour un petit, à la distance d’un bras : l’adulte peut le rattraper tout de suite.'], ['Et avec des brassards ?', 'Ils aident, mais un adulte regarde toujours. Une bouée ou un matelas gonflable, eux, ne protègent pas : ce sont des jouets.'], ['D’où vient le mot « piscine » ?', 'Du latin piscina, un bassin… à poissons ! Piscis veut dire poisson. Les Romains ont ensuite donné ce nom à des bassins où l’on se baigne.']],
    methode: 'Une tâche à tout le monde n’est à personne : donne-lui un nom.', maison: 'Avec un adulte : fabriquez un badge « Je regarde ». Celui qui le porte pose son téléphone.', jeux: [['jeu-village', 'Décider ensemble'], ['jeu-origines', 'D’où viennent les mots ?']] });

  var PARCOURS = [['Tomber en arrière', 'Le parcours commence au bord du bassin. Comment entre-t-on dans l’eau ?'], ['Passer sous un obstacle', 'Juste après l’entrée, il y a quelque chose à franchir.'], ['20 mètres sur le ventre', 'Après l’obstacle, on nage d’abord en regardant l’eau.'], ['20 mètres sur le dos', 'Il ne reste que la longueur où l’on regarde le ciel.']];
  L.push({ id: 'nager', lieu: 1, niv: 8, doigts: [0, 2], titre: 'Savoir nager, au collège', ico: ico('nage'),
    init: function () { return { i: 0, l: P.melange([0, 1, 2, 3]), k: 0, o: {} }; },
    scene: function (e) {
      var s = carrelage() + r(14, 14, 332, 128, 16, '#fff', S2) + r(22, 22, 316, 112, 11, 'url(#bBassin)', S1), i, X = 60, Y = 50, rot = 0, k = e.k, cache = 0;
      s += t('M30 78H330', 3, '#fff', ' stroke-dasharray="9 7"') + r(86, 24, 12, 50, 3, '#ffd02e', S1) + (e.o.ordre && !e.o.va ? '' : D.gens(180, 236, 0.900, avec(SAUVETEUR, { d: 'hanche' })));
      s += [[54, 50], [92, 50], [212, 50], [180, 106]].map(function (q, i) { return i < e.i ? '' : c(q[0], q[1], 17, i === e.i && e.o.ordre ? '#ffc445' : '#fff', S2) + x(q[0], q[1] + 6.500, 19, String(i + 1)); }).join('');
      if (e.o.va) { if (k < 0.120) X = mix(28, 66, k / 0.120); else if (k < 0.220) { X = mix(66, 120, (k - 0.120) / 0.100); cache = X > 78 && X < 106; } else if (k < 0.420) X = mix(120, 216, (k - 0.220) / 0.200); else if (k < 0.500) X = 216; else if (k < 0.600) X = mix(216, 306, (k - 0.500) / 0.100); else if (k < 0.780) { X = mix(306, 180, (k - 0.600) / 0.180); Y = 106; } else if (k < 0.880) { X = 180; Y = 106; } else { X = mix(180, 56, (k - 0.880) / 0.120); Y = 106; } rot = k < 0.600 ? 90 : -90;
        var arret = k >= 0.420 && k < 0.500 || k >= 0.780 && k < 0.880, dos = k >= 0.600 || k < 0.120, m = Math.sin(k * 90); s += '<g opacity="' + (cache ? 0.300 : 1) + '">' + D.etoile(X, Y, 0.520, { b: arret ? 1 : 0.500 + 0.450 * m, j: arret ? 1 : 0.300 + 0.300 * m, peau: PX[2], haut: '#e9573e', tif: '#2b2220' }, rot) + '</g>' + (cache ? r(86, 24, 12, 50, 3, '#ffd02e', S1) : '') + (arret ? D.panneau(k < 0.600 ? 216 : 180, k < 0.600 ? 104 : 54, 150, 'Sans avancer : ' + Math.min(15, 1 + Math.floor((k < 0.600 ? (k - 0.420) / 0.080 : (k - 0.780) / 0.100) * 15)) + ' s', 0, 16) : k > 0 && k < 1 && dos && k > 0.600 ? x(260, 60, 17, 'Sur le dos', blanc()) : ''); }
      if (e.o.ordre && !e.o.va) s += D.zone('eau', 'Le parcours', 22, 22, 316, 112) + e.l.map(function (q, i) { return q < e.i ? '' : D.piece('p' + q, PARCOURS[q][0], 94 + (i % 2) * 172, 180 + Math.floor(i / 2) * 68, D.fiche(164, 60) + D.ecrit(0, 0, 18, PARCOURS[q][0], 14), 164, 60); }).join('');
      return s;
    },
    poser: function (e, q, z, Z) { var i = +q.slice(1); if (i !== e.i) return PARCOURS[e.i][1]; e.i++; Z.bruit('pose'); },
    outils: function (e) { return e.o.va && e.k < 1 ? [{ nom: 'Regarder le parcours', cl: 'un', f: function (e, Z) { Z.anime(9000, function (k) { e.k = k; }); } }] : []; },
    etapes: [{ dit: '« Savoir nager en sécurité », est-ce aller vite ?', pari: ['Oui, il faut être rapide', 'Non, c’est autre chose'] },
      { dit: 'Voici le parcours demandé à l’école. Dans quel ordre, à ton avis ?', ouvre: 'ordre', si: function (e) { return e.i >= 4; }, oui: 'C’est bien l’ordre.' },
      { dit: 'Regarde quelqu’un le passer, sans lunettes et sans toucher le bord.', ouvre: 'va', si: function (e) { return e.k >= 1; }, oui: 'Réussi !' },
      { dit: 'Deux fois, il reste quinze secondes sans avancer. À quoi bon ?', choix: ['À savoir attendre de l’aide', 'À perdre du temps'], oui: 'Oui ! Personne ne regarde le chrono : on vérifie que tu peux tenir en sécurité.', non: 'Pense à quelqu’un de fatigué, loin du bord.' },
      { dit: '« Nager » vient d’un mot latin, navigare. Que voulait-il dire ?', choix: ['Aller en bateau', 'Attraper des poissons'], oui: 'Oui, comme naviguer ! Et chez les marins, nager a longtemps voulu dire ramer.', non: 'Dis-le tout haut, navigare : à quel mot français ressemble-t-il ?' }],
    retenir: 'Savoir nager en sécurité : entrer, avancer, se reposer, et savoir qui appeler.',
    cartes: [['Quand le passe-t-on ?', 'À l’école, à partir du CM1, et au plus souvent avant la fin de la sixième. Des enseignants et des professionnels font passer le test.'], ['Et si je le réussis ?', 'Tu sais nager en sécurité à la piscine, ou dans un endroit calme et surveillé. En mer, avec des vagues et du courant, c’est une autre affaire.'], ['Que faut-il savoir en plus ?', 'À qui parler s’il y a un problème, les règles de la piscine, et dans quels endroits ne pas aller. Tu les connais déjà : c’est la main de l’eau !']],
    methode: 'Devant une longue épreuve, découpe-la et apprends chaque morceau.', maison: 'Avec un adulte : demandez à la piscine la plus proche quand ont lieu les leçons.', jeux: [['jeu-olympiades', 'Des sports et des records'], ['jeu-origines', 'D’où viennent les mots ?']] });

  /* ════════ 3. LA PLAGE ════════ */
  var JOURS = [{ f: 'v', b: 0, dit: 'Drapeau vert.' }, { f: 'j', b: 1, dit: 'Drapeau jaune.' }, { f: 'r', b: 2, dit: 'Drapeau rouge.' }], NONS = { v: 'Vert : la baignade est surveillée, sans danger particulier. Regarde la mer.', j: 'Jaune : il y a un danger, mais la baignade reste permise. On redouble d’attention.', r: 'Rouge : la baignade est interdite. Personne ne va dans l’eau.' };
  L.push({ id: 'drapeaux', lieu: 2, niv: 3, doigts: [2], titre: 'Lire les drapeaux', ico: ico('drapeaux'),
    init: function () { return { l: P.melange([0, 1, 2]), i: 0, m: [0, 0], o: {} }; },
    scene: function (e) {
      var q = e.o.lire && e.i < 3 ? JOURS[e.l[e.i]] : null, h = q ? [2, 9, 19][q.b] : 3, s = r(-700, -560, 1760, 700, 0, 'url(#bCiel)'), i, Y; s += (q && q.b === 2 ? r(-700, -560, 1760, 700, 0, '#7f93ad', ' opacity=".45"') + D.nuage(80, 36, 1.300) + D.nuage(250, 26, 1.500) : D.soleil(56, 38) + D.nuage(290, 34, 0.800));
      s += r(-700, 104, 1760, 700, 0, 'url(#bMer)');
      for (i = 0; i < 4; i++) { Y = 118 + i * 19; s += p('M-700 ' + Y + Array.apply(null, Array(22)).map(function (_, j) { return 'q20-' + h + ' 40 0t40 0'; }).join('') + 'V' + (Y + 24) + 'H-700Z', ['#2f97c9', '#3aa6d2', '#4cb7da', '#6bcbe2'][i]) + (h > 6 ? t('M-700 ' + Y + Array.apply(null, Array(22)).map(function () { return 'q20-' + h + ' 40 0t40 0'; }).join(''), h > 12 ? 4 : 2.500, '#fff', ' opacity=".9"') : ''); }
      s += p('M-700 196Q-100 186 100 194T420 190T1060 196V900H-700Z', 'url(#bSable)') + t('M-700 197Q-100 187 100 195T420 191T1060 197', 4, '#fff', ' opacity=".8"');
      s += D.poste(e.o.zone ? 180 : 262, 236, 1.150) + D.gens(e.o.zone ? 222 : 312, 250, 0.900, avec(SAUVETEUR, { d: 'hanche' })) + (e.o.zone && combien(e.m) < 2 ? '' : D.parasol(20, 268, 0.900, '#3f8fd0'));
      if (q) s += D.drapeau(96, 252, 2.100, q.f, 80);
      else if (e.o.zone || e.i >= 3) s += D.drapeau(112, 226, 0.800, 'v', 88);
      if (e.o.lire && !e.o.zone) s += JOURS.map(function (_, i) { return c(162 + i * 18, 282, 6, i < e.i ? '#ffc445' : '#fff', S1); }).join('');
      if (e.o.zone) { s += [60, 316].map(function (X, i) { return D.zone('z' + i, i ? 'À droite' : 'À gauche', X - 38, 122, 76, 100, e.m[i] ? D.drapeau(X - 12, 214, 1.300, 'z') : el(X, 210, 20, 6, 'rgba(120,80,20,.3)') + t('M' + X + ' 208V150', 3, '#fff', ' stroke-dasharray="6 6"')); }).join(''); if (combien(e.m) < 2) s += tiroir(238) + [0, 1].map(function (i) { return i < combien(e.m) ? '' : D.piece('f' + i, 'Un drapeau rouge et jaune', 120 + i * 120, 267, a(-22, 25, D.drapeau(0, 0, 0.800, 'z', 58)), 78, 56); }).join(''); else s += x(180, 160, 21, 'Ici, on surveille', blanc()); }
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.m[i]) return 'Il y en a déjà un. Il faut un drapeau de chaque côté.'; e.m[i] = 1; Z.bruit('pose'); },
    outils: function (e) { return e.o.lire && !e.o.zone && e.i < 3 ? ['On se baigne, avec un adulte', 'Prudence : l’adulte tout contre moi', 'On reste sur le sable'].map(function (m, i) { return { nom: m, f: function (e, Z) { var q = JOURS[e.l[e.i]]; if (q.b !== i) { Z.bruit('non'); Z.dire(NONS[q.f]); return; } e.i++; Z.bruit('droit'); if (e.i < 3) Z.dire('Oui ! Un autre jour. ' + JOURS[e.l[e.i]].dit, 'content'); } }; }) : []; },
    etapes: [{ dit: 'Un drapeau flotte à la plage. À quoi sert-il ?', pari: ['À faire joli', 'À parler aux baigneurs'] },
      { dit: 'Regarde la mer et le drapeau. Que décides-tu ?', ouvre: 'lire', si: function (e) { return e.i >= 3; }, oui: 'Tu sais lire les trois couleurs.', aussi: function (e) { return e.i < 3 ? JOURS[e.l[e.i]].dit : ''; } },
      { dit: 'Deux drapeaux rouge et jaune disent où l’on surveille. Plante-les.', ouvre: 'zone', si: function (e) { return combien(e.m) === 2; }, oui: 'On se baigne entre les deux !' },
      { dit: 'Et le drapeau violet, que dit-il ?', choix: ['L’eau est polluée, ou il y a des méduses', 'La mer est très calme'], oui: 'Oui : pollution, ou animaux dangereux. On se renseigne au poste de secours.', non: 'Le violet ne parle pas des vagues, mais de ce qu’il y a dans l’eau.' },
      { dit: 'Aucun drapeau, aucun sauveteur. On se baigne ?', choix: ['Non, on cherche une plage surveillée', 'Oui, personne ne l’interdit'], oui: 'Oui ! Là où l’on surveille, les secours arrivent plus vite.', non: 'Pas de drapeau, c’est peut-être que personne ne regarde.' }],
    retenir: 'Vert, jaune, rouge : je lis le drapeau avant de regarder l’eau.',
    cartes: [['Les drapeaux ont-ils toujours été ainsi ?', 'Non. Ils ont changé en France en mars 2022 : l’orange est devenu jaune, et les fanions bleus de la zone surveillée sont devenus rouge et jaune.'], ['Pourquoi avoir changé ?', 'Pour utiliser les mêmes signes que dans beaucoup d’autres pays. Un voyageur comprend alors sans connaître la langue.'], ['Et le damier noir et blanc ?', 'Il marque l’endroit réservé aux planches et aux autres sports sur l’eau. On ne se baigne pas là.']],
    methode: 'Un bon signe se comprend sans parler : une couleur, une idée.', maison: 'À la plage, avec un adulte : en arrivant, cherchez les drapeaux et le poste de secours avant de poser les serviettes.', jeux: [['jeu-route', 'Lire les panneaux de la rue'], ['jeu-3d-ocean', 'Plonge dans l’océan']] });

  // la plage vue d'en haut : le large en haut, le sable en bas
  function plage(o) {
    var s = r(-700, -560, 1760, 1500, 0, 'url(#bSable)') + p('M-700-560H1060V204Q700 188 360 202T0 200T-700 206Z', '#1f6fae') + r(-700, -40, 1760, 236, 0, 'url(#bMer)') + p('M-700 196H1060V204Q700 188 360 202T0 200T-700 206Z', '#9fe3e0') + t('M-700 206Q-350 194 0 200T360 202T1060 204', 5, '#fff', ' opacity=".9"');
    [[0, 150], [1, 176]].forEach(function (q) { (o.passage ? [[-690, 148], [212, 1050]] : [[-690, 1050]]).forEach(function (z) { var d = '', X; for (X = z[0]; X + 36 <= z[1]; X += 36) d += (d ? '' : 'M' + X + ' ' + (q[1] - (X > 200 ? 3 : 0))) + 'q9-7 18 0t18 0'; s += t(d, 4 - q[0], '#fff', ' opacity=".85"'); }); });
    return s;
  }
  var SPOTS = [['Entre les drapeaux rouge et jaune', 190, 214], ['Près du damier', 60, 214], ['Près des rochers, sans personne', 316, 214]], PASLA = ['', 'Le damier noir et blanc réserve l’endroit aux planches et aux voiles.', 'Personne ne surveille ici. Cherche les deux drapeaux rouge et jaune.'];
  L.push({ id: 'ou', lieu: 2, niv: 4, doigts: [1, 2], titre: 'Où se baigner ?', ico: ico('parasol'),
    init: function () { return { ou: -1, d: 0, o: {} }; },
    scene: function (e) {
      var s = plage({}) + p('M286 146Q292 118 314 122T346 112T376 150T364 190T318 184T286 146Z', 'url(#bRoc)', S2) + p('M300 146Q308 132 322 138T346 130T360 152', 'none', ' stroke="#fff" stroke-width="3" opacity=".6"') + a(56, 96, p('M-9 22Q-13-10 0-26Q13-10 9 22Z', '#ffd02e', S2) + t('M0-20V20', 2)) + a(92, 132, p('M-7 18Q-10-8 0-21Q10-8 7 18Z', '#e9573e', S2) + p('M2 6L30-20Q34 4 4 14Z', '#fff', S2));
      s += D.drapeau(6, 222, 0.880, 'd') + D.drapeau(84, 222, 0.880, 'd') + D.drapeau(138, 222, 0.920, 'z') + D.drapeau(236, 222, 0.920, 'z') + D.tete(176, 122, 0.660, { peau: PX[2], haut: '#3dae68' }) + D.tete(218, 142, 0.660, { peau: PX[0], haut: '#ffd02e', tif: '#c08a3e' }) + D.poste(190, 214, 0.640);
      if (e.o.choisir) s += SPOTS.map(function (q, i) { return D.zone('z' + i, q[0], q[1] - 40, 200, 80, 62, e.ou === i ? D.parasol(q[1] - 4, 244, 0.850) : ''); }).join('');
      if (e.o.choisir && e.ou < 0) s += r(6, 236, 348, 60, 14, 'rgba(255,250,236,.93)', S2) + D.piece('s', 'Le parasol', 180, 266, D.parasol(0, 0, 1), 72, 58);
      if (e.o.demande) s += D.g('adulte', 'Demander à l’adulte', r(236, 206, 76, 92, 14, '#fff', ' fill-opacity="' + (e.d ? 0 : 0.500) + '"') + D.gens(274, 292, 0.800, avec(ADULTE, { d: e.d ? 'haut' : 'bas' }))) + D.g('mer', 'Courir vers l’eau', r(142, 138, 96, 60, 14, '#fff', ' fill-opacity="' + (e.d ? 0 : 0.280) + '"')) + D.gens(116, 288, 0.640, { peau: PX[0], tif: '#6b4326', haut: '#e9573e', bas: '#2f4a7a', nu: 1, d: e.d ? 'haut' : 'bas', yeux: 1.500 }) + (e.d ? a(226, 236, D.R.oeil(), 1) : '');
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (i) return PASLA[i]; e.ou = 0; Z.bruit('pose'); },
    toucher: { adulte: function (e, Z) { if (!e.d) { e.d = 1; Z.bruit('droit'); } }, mer: function (e, Z) { if (!e.d) { Z.bruit('non'); Z.dire('Attends ! À qui faut-il demander d’abord ?'); } } },
    etapes: [{ dit: 'Vue d’en haut, où cette plage est-elle la plus sûre ?', pari: ['Près des rochers', 'Entre les drapeaux', 'Là où il y a de la place'] },
      { dit: 'Pose le parasol là où l’on peut se baigner.', ouvre: 'choisir', si: function (e) { return e.ou === 0; }, oui: 'Entre les drapeaux, le poste de secours te voit.' },
      { dit: 'Tu as très envie d’y aller ! Touche ce que tu fais d’abord.', ouvre: 'demande', si: function (e) { return e.d > 0; }, oui: 'Je demande. L’adulte vient, et il regarde.' },
      { dit: 'Le vent emporte ton ballon sur l’eau. Que fais-tu ?', choix: ['Je le laisse et je le dis à un adulte', 'Je cours vite le chercher'], oui: 'Oui. Un ballon se remplace, toi non.', non: 'Le vent est plus rapide que toi. Qui faut-il prévenir avant d’aller dans l’eau ?' }],
    retenir: 'Je me baigne entre les drapeaux, et je demande avant d’y aller.',
    cartes: [['Et si je me perds sur la plage ?', 'Le poste de secours est haut, et marqué de rouge et jaune, pour être vu de loin. En arrivant, repère-le avec ton adulte.'], ['Qui sont les Sauveteurs en Mer ?', 'Des bénévoles, partout sur les côtes de France. Leur association est née en 1967, de deux plus anciennes. La première datait de 1865, et ses canots avançaient à la rame !']],
    methode: 'Regarde la plage entière avant de choisir ta place.', maison: 'Avec un adulte : dessinez une plage vue d’en haut, avec les drapeaux, le poste et votre serviette.', jeux: [['jeu-tresor', 'Lire une carte'], ['jeu-habiter/#marseille', 'Pourquoi un port est là']] });

  function fleche(X, Y, d) { return a(X, Y, t('M0 16V-12M-8-4L0-13L8-4', 5, '#fff', ' opacity=".9"'), 1, d ? 180 : 0); }
  L.push({ id: 'courant', lieu: 2, niv: 6, doigts: [2, 4], titre: 'Le ballon qui s’en va', ico: ico('courant'),
    init: function () { return { vus: [0, 0, 0], ou: -1, k: 0, qui: -1, n: [0, 0], o: {} }; },
    scene: function (e) {
      var T = P.DUREE, s = plage({ passage: 1 }) + p('M150 196Q156 120 144 44H216Q204 120 210 196Z', '#1f78b0', ' opacity=".38"'), i, y, D0 = P.DEPARTS, q = e.ou;
      if (combien(e.vus) === 3) s += [78, 120, 162].map(function (Y) { return fleche(180, Y); }).join('') + [[40, 150], [112, 156], [250, 156], [322, 150]].map(function (z) { return fleche(z[0], z[1] + 12, 1); }).join('');
      if (e.o.lacher && !e.o.nager) {
        s += D0.map(function (z, i) { var y1 = P.derive(z[0], z[1], T); return D.zone('z' + i, ['À gauche', 'Au milieu', 'À droite'][i], z[0] - 44, 92, 88, 104, e.vus[i] ? t('M' + z[0] + ' ' + z[1] + 'V' + n1(y1), 3, '#ffe27a', ' stroke-dasharray="3 7"') + a(z[0], y1, D.O.ballon(), 0.800) : c(z[0], z[1], 24, '#fff', ' fill-opacity=".3" stroke="#fff" stroke-width="3" stroke-dasharray="6 5"')); }).join('');
        if (q >= 0 && e.k < 1) s += a(D0[q][0] + Math.sin(e.k * 20) * 3, P.derive(D0[q][0], D0[q][1], e.k * T), D.O.ballon(), 0.950);
        if (combien(e.vus) < 3 && !(q >= 0 && e.k > 0 && e.k < 1)) s += tiroir(232) + D.piece('b', 'Le ballon', 180, 264, D.O.ballon(), 76, 58);
      }
      if (e.o.nager) {
        i = e.qui; var nage = i === 0 ? P.NAGE : 0, K = i < 0 ? 0 : e.k; y = P.derive(180, 124, K * T, nage); if (i === 1) y = Math.max(52, y); var f = i < 0 ? 1 : P.force(nage, K * T);
        s += D.tete(180, y, 0.900, avec(NAGEUR, { signe: i === 1 ? 2 : 0 })) + r(20, 14, 150, 30, 10, 'url(#bPapier)', S2) + x(52, 35, 17, 'Force') + r(84, 22, 78, 14, 6, '#e3dccb', S1) + r(84, 22, 78 * f, 14, 6, f < 0.350 ? '#e2362b' : f < 0.700 ? '#ffb629' : '#3dae68', S1);
        s += D.poste(286, 246, 0.700) + (i === 1 && K > 0.550 ? a(mix(262, 206, (K - 0.550) / 0.450), mix(186, y + 6, (K - 0.550) / 0.450), p('M-24-4Q0-12 24-4Q18 10 0 10T-24-4Z', '#ffd02e', S2) + D.tete(0, -6, 0.620, SAUVETEUR)) : D.gens(322, 262, 0.640, avec(SAUVETEUR, { d: i === 1 && K > 0.250 ? 'haut' : 'bas' })));
      }
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (e.vus[i]) return 'Tu as déjà vu ici. Essaie un autre rond.'; e.ou = i; e.k = 0; Z.anime(3200, function (k) { e.k = k; if (k >= 1) e.vus[i] = 1; }); },
    outils: function (e) { return e.o.nager ? ['Il nage contre le courant', 'Il flotte et fait signe'].map(function (m, i) { return { nom: m, cl: e.n[i] ? '' : 'un', f: function (e, Z) { e.qui = i; e.k = 0; Z.anime(4600, function (k) { e.k = k; if (k >= 1) e.n[i] = 1; }); } }; }) : []; },
    etapes: [{ dit: 'Les vagues roulent vers le sable. Où ira un ballon posé sur l’eau ?', pari: ['Vers le sable', 'Vers le large', 'Cela dépend de l’endroit'] },
      { dit: 'Pose le ballon dans chacun des trois ronds, et regarde.', ouvre: 'lacher', si: function (e) { return combien(e.vus) === 3; }, oui: 'Au milieu, il file vers le large !' },
      { dit: 'Par où repart toute l’eau que les vagues apportent ?', choix: ['Par un passage dans le sable', 'Elle disparaît dans le sable'], oui: 'Oui : toute l’eau se presse au même endroit. C’est un courant, comme une rivière dans la mer.', non: 'Suis le ballon du milieu : il te montre le chemin de l’eau.' },
      { dit: 'Un nageur est pris dedans. Essaie les deux façons.', ouvre: 'nager', si: function (e) { return e.n[0] && e.n[1]; }, oui: 'Contre le courant, il s’épuise sans avancer. En flottant, il garde sa force, et on le voit.' },
      { dit: 'Le courant t’emporte. Que fais-tu ?', choix: ['Je flotte sur le dos, je fais signe, j’appelle', 'Je nage de toutes mes forces vers le sable'], oui: 'Oui ! On ne lutte pas : on se laisse porter, et on appelle.', non: 'Regarde la force du nageur : même un très bon nageur perd contre le courant.' }],
    retenir: 'Un courant m’emporte ? Je ne lutte pas : je flotte, je fais signe, j’appelle.',
    cartes: [['Est-ce que le courant va jusqu’au bout du monde ?', 'Non, il faiblit en allant au large. Un bon nageur peut alors nager le long de la plage, puis revenir là où les vagues poussent vers le sable.'], ['Cet endroit a-t-il un nom ?', 'Dans le sud-ouest de la France, on parle de baïnes : de grandes cuvettes de sable. En gascon, le mot veut dire « petite bassine ».'], ['Et la Lune, que vient-elle faire là ?', 'Elle attire l’eau et fait les marées. Quand la mer monte ou descend, l’eau entre dans les cuvettes et en sort : le courant change au fil de la journée.']],
    methode: 'Pour voir une chose invisible, regarde ce qu’elle déplace : ici, un ballon.', maison: 'Avec un adulte : dans l’évier qui se vide, suivez une petite feuille. Où va-t-elle le plus vite ?', jeux: [['jeu-habiter/#gois', 'La route que la marée recouvre'], ['jeu-planetes', 'La Lune et la Terre']] });

  /* ════════ 4. LE LAC ET LA RIVIÈRE ════════ */
  var RIVES = [['Le barrage', 'Le barrage aspire l’eau. C’est interdit, et très dangereux.'], ['L’écluse du canal', 'Se baigner dans un canal est interdit : des bateaux passent, et l’eau bouge d’un coup.'], ['La plage du lac', '']];
  L.push({ id: 'riviere', lieu: 3, niv: 6, doigts: [2], titre: 'L’eau qui a l’air calme', ico: ico('feuille'),
    init: function () { return { vus: [0, 0], ou: -1, k: 0, s: -1, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 1500, 0, 'url(#bPre)'), i;
      if (e.o.choisir) {      // le pays d'en haut : le barrage, le canal et son écluse, la plage surveillée du lac
        s += t('M-700 60Q-60 70 60 84T190 70', 36, '#f1dfae') + t('M-700 60Q-60 70 60 84T190 70', 30, '#4fa9cd') + p('M170 66C180 20 270 4 330 20S396 96 350 132S196 140 170 66Z', 'url(#bLac)', ' stroke="#f1dfae" stroke-width="6"') + p('M-700 196H1060V228H-700Z', '#5f9fb8', ' stroke="#c9c2ae" stroke-width="6"') + D.rides([[230, 60], [290, 90], [20, 212], [250, 214], [-60, 212]]);
        s += a(72, 84, r(-9, -26, 18, 52, 3, '#c9c6d6', S2) + t('M-5-16H5M-5 0H5M-5 16H5', 3, '#8f8ca6')) + D.rides([[88, 78], [96, 92]], '#fff', 3) + a(128, 212, r(-8, -22, 7, 44, 1, '#7a5030', S1) + r(28, -22, 7, 44, 1, '#7a5030', S1)) + a(196, 212, p('M-22-9H16Q26 0 16 9H-22Z', '#e9573e', S2) + r(-14, -5, 16, 10, 2, '#fff', S1));
        s += D.pin(40, 140, 1) + D.pin(140, 24, 1) + D.pin(20, 22, 1) + D.pin(116, 150, 0.900) + D.pin(-40, 120, 1.100) + D.pin(400, 160, 1.200) + p('M286 134Q310 144 344 130L352 152Q316 166 284 152Z', 'url(#bSable)') + D.drapeau(274, 150, 0.580, 'z') + D.drapeau(328, 150, 0.580, 'z') + D.poste(312, 166, 0.440);
        s += [[72, 84, 78, 78], [128, 212, 88, 60], [312, 130, 84, 78]].map(function (q, i) { return D.zone('z' + i, RIVES[i][0], q[0] - q[2] / 2, q[1] - q[3] / 2, q[2], q[3], e.s === i ? D.parasol(q[0] + 4, q[1] + 26, 0.640) : ''); }).join('') + x(72, 136, 16, 'Barrage', blanc()) + x(128, 186, 16, 'Écluse', blanc()) + x(270, 184, 16, 'Lac surveillé', blanc());
        return s + (e.s < 0 ? tiroir(238) + D.piece('s', 'Le parasol', 180, 267, D.parasol(0, 0, 0.950), 72, 56) : '');
      }
      s += r(-700, 44, 1760, 150, 0, '#e2cf9c') + r(-700, 52, 1760, 134, 0, '#3f9fc6') + r(-700, 52, 1760, 30, 0, '#6cbfd8', ' opacity=".7"') + r(-700, 160, 1760, 26, 0, '#6cbfd8', ' opacity=".7"') + D.rides([[30, 74], [-60, 130], [150, 110], [90, 168], [200, 150]], '#d8f3fa');
      s += r(262, 34, 26, 170, 4, '#c9c6d6', S2) + [60, 100, 140, 178].map(function (Y) { return r(267, Y - 10, 16, 14, 2, '#8f8ca6', S1); }).join('') + r(288, 52, 800, 134, 0, '#bfe6f2') + D.rides([[300, 80, 1.200], [312, 112, 1.200], [300, 148, 1.200], [330, 172, 1.200], [346, 96, 1.200]], '#fff', 4) + D.pin(40, 20, 1) + D.pin(120, 14, 0.900) + D.pin(214, 22, 1) + D.pin(330, 18, 1) + D.pin(60, 214, 0.900) + D.pin(330, 220, 1) + x(240, 220, 16, 'Barrage', blanc());
      if (e.o.feuille) {
        s += [[78, 'Près du bord'], [132, 'Au milieu']].map(function (q, i) { return D.zone('z' + i, q[1], 12, q[0] - 25, 236, 50, e.vus[i] ? t('M40 ' + q[0] + 'H' + n1(P.feuille(i, 5)), 3, '#ffe27a', ' stroke-dasharray="' + (i ? '14 10' : '4 7') + '"') + a(P.feuille(i, 5), q[0], D.O.feuille(), 0.700) : c(40, q[0], 22, '#fff', ' fill-opacity=".3" stroke="#fff" stroke-width="3" stroke-dasharray="6 5"')); }).join('');
        if (e.ou >= 0 && e.k > 0 && e.k < 1) s += a(P.feuille(e.ou, e.k * 5), e.ou ? 132 : 78, D.O.feuille(), 0.900, e.k * 200); else if (combien(e.vus) < 2) s += tiroir(230) + D.piece('f', 'Une feuille', 180, 263, D.O.feuille(), 80, 60);
      }
      return s;
    },
    poser: function (e, q, z, Z) { var i = +z.slice(1); if (q === 's') { if (i < 2) return RIVES[i][1]; e.s = 2; Z.bruit('pose'); return; } if (e.vus[i]) return 'Ici, tu as déjà vu. Essaie l’autre endroit.'; e.ou = i; e.k = 0; Z.anime(3600, function (k) { e.k = k; if (k >= 1) e.vus[i] = 1; }); },
    etapes: [{ dit: 'Cette rivière est toute lisse. Est-elle sans danger ?', pari: ['Oui, elle est calme', 'On ne peut pas savoir'] },
      { dit: 'Pose une feuille près du bord, puis une au milieu. Laquelle file ?', ouvre: 'feuille', si: function (e) { return combien(e.vus) === 2; }, oui: 'Celle du milieu file droit sur le barrage !' },
      { dit: 'Qu’est-ce que la surface de l’eau ne montre pas ?', choix: ['Le courant, les trous, le froid', 'Rien, on voit tout'], oui: 'Oui : tout cela se cache dessous. Voilà pourquoi on choisit un endroit surveillé.', non: 'L’eau était lisse, et pourtant la feuille a filé.' },
      { dit: 'Trois endroits, vus d’en haut. Où poser le parasol ?', ouvre: 'choisir', si: function (e) { return e.s === 2; }, oui: 'Une plage, des drapeaux, un sauveteur : c’est là.' }],
    retenir: 'Une eau lisse peut cacher un courant : je vais là où l’on surveille.',
    cartes: [['Pourquoi l’eau file-t-elle au milieu ?', 'Près du bord, elle frotte contre la terre et les herbes, et cela la ralentit. Au milieu, rien ne la retient.'], ['Peut-on jouer près d’un barrage ?', 'Non. Un barrage crée des remous et des courants très forts, souvent invisibles à la surface. La baignade y est interdite, avant comme après.'], ['Est-ce plus froid qu’une piscine ?', 'Souvent, oui. Une piscine est chauffée, un lac non, et en montagne son eau vient parfois de la neige fondue.']],
    methode: 'Ne te fie pas à l’apparence : trouve un petit essai qui montre ce qui est caché.', maison: 'Avec un adulte : dans une bassine, faites tourner l’eau. Une feuille file-t-elle plus vite au bord ? Videz-la après.', jeux: [['jeu-meteo', 'Le voyage de l’eau'], ['jeu-france', 'Les fleuves de France']] });

  L.push({ id: 'secours', lieu: 3, niv: 5, doigts: [4], titre: 'Aider sans sauter', ico: ico('bouee', 1.500),
    init: function () { return { a: 0, l: 0, k: 0, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 700, 0, 'url(#bCiel)') + D.nuage(70, 32, 0.900) + D.nuage(280, 22, 0.700) + p('M-700 104L-200 60L-60 96L40 58L130 98L210 62L330 100L460 56L1060 104V130H-700Z', '#7fb58a') + D.sapin(20, 116, 0.800) + D.sapin(46, 118, 0.700) + D.sapin(326, 116, 0.900) + D.sapin(300, 118, 0.700) + r(-700, 112, 1760, 900, 0, 'url(#bLac)') + D.rides([[150, 136], [210, 200], [330, 150], [130, 226], [300, 222], [420, 180], [-80, 140]]);
      s += D.tete(268, 176, 1.250, avec(NAGEUR, { signe: e.l ? 0 : 1 })) + (e.l ? D.bouee(268, 186, 17) : '');
      s += p('M-700 206H118V222H-700Z', 'url(#bBois)', S2) + t('M20 222V262M62 222V262M106 222V262', 8, '#7a5030') + [0, 28, 56, 84].map(function (X) { return t('M' + X + ' 208V220', 1.600, '#7a5030'); }).join('') + D.gens(78, 210, 0.800, { peau: PX[0], tif: '#6b4326', haut: '#e9573e', bas: '#2f4a7a', d: e.k > 0 ? 'tend' : 'bas', g: e.a && !e.o.lancer ? 'haut' : 'bas', yeux: 1.500, rond: e.o.appeler && !e.o.lancer });
      if (e.a) s += D.gens(28, 210, 1.020, avec(ADULTE, { d: 'tel', yeux: 1.500 }));
      if (e.k > 0 && !e.l) s += D.bouee(mix(100, 268, e.k), mix(150, 186, e.k) - Math.sin(e.k * Math.PI) * 66, 15) + t('M100 160Q' + n1(mix(110, 190, e.k)) + ' ' + n1(200 - 60 * Math.sin(e.k * Math.PI)) + ' ' + n1(mix(100, 268, e.k)) + ' ' + n1(mix(150, 186, e.k) - Math.sin(e.k * Math.PI) * 66), 2.400, '#fff');
      if (e.o.lancer) { s += D.zone('lui', 'Vers le nageur', 220, 124, 96, 88); if (!e.l && !(e.k > 0)) s += tiroir(232) + D.piece('caillou', 'Un caillou', 70, 264, D.O.caillou(), 84, 58) + D.piece('bouee', 'Une bouée', 180, 264, D.O.bouee(), 84, 58) + D.piece('serviette', 'Une serviette', 290, 264, a(0, 0, D.O.serviette(), 1, 90), 84, 58); }
      return s;
    },
    poser: function (e, q, z, Z) { if (q === 'caillou') return 'Le caillou coule, et il fait mal. Il faut quelque chose qui flotte.'; if (q === 'serviette') return 'La serviette boit l’eau et ne porte personne. Cherche ce qui flotte.'; Z.anime(1500, function (k) { e.k = k; if (k >= 1) e.l = 1; }); },
    outils: function (e) { return e.o.appeler && !e.a ? [{ nom: 'Je saute pour l’aider', f: function (e, Z) { Z.bruit('non'); Z.dire('Stop ! Reste au bord. Si tu sautes, il y aura deux personnes à aider.'); } }, { nom: 'J’appelle un adulte, très fort', f: function (e, Z) { e.a = 1; Z.bruit('droit'); } }] : []; },
    etapes: [{ dit: 'Un nageur est fatigué, il n’arrive plus à revenir. Tu es sur le ponton.', pari: ['Je saute', 'J’appelle', 'Je ne sais pas'] },
      { dit: 'Que fais-tu en premier ?', ouvre: 'appeler', si: function (e) { return e.a > 0; }, oui: 'Un adulte arrive, et il appelle les secours.' },
      { dit: 'Et depuis le bord, que lui envoyer ?', ouvre: 'lancer', si: function (e) { return e.l > 0; }, oui: 'La bouée le porte. Il peut attendre les secours.' },
      { dit: 'Pourquoi ne pas sauter, même si l’on nage bien ?', choix: ['On pourrait être deux en difficulté', 'On abîmerait ses habits'], oui: 'Oui. Aider, c’est d’abord ne pas se mettre en danger. Appeler, c’est déjà sauver.', non: 'Pense à ce qui se passe si toi aussi, tu te fatigues.' },
      { dit: 'Une personne en difficulté dans l’eau crie-t-elle toujours ?', choix: ['Non, elle est souvent silencieuse', 'Oui, on l’entend de loin'], oui: 'Oui : souvent, ni cri ni grand geste. Voilà pourquoi il faut regarder, pas seulement écouter.', non: 'On le croit souvent. En vrai, elle ne fait souvent aucun bruit.' }],
    retenir: 'Je ne saute pas : j’appelle, puis je lance ou je tends quelque chose.',
    cartes: [['Et sans bouée ?', 'On peut tendre une perche ou envoyer une corde, en restant au bord. Et surtout, on appelle.'], ['Que faire en attendant les secours ?', 'Ne pas quitter la personne des yeux. Si tu es seul et dois aller chercher de l’aide, pose un repère au bord : un tee-shirt, une serviette.'], ['D’où vient le mot « bouée » ?', 'Sans doute d’un vieux mot des Pays-Bas, boeye. Il voulait peut-être dire « signal » : les premières bouées montraient le chemin aux bateaux.']],
    methode: 'Avant d’agir vite, une question : est-ce que je me mets en danger aussi ?', maison: 'Avec un adulte : dans l’herbe, lancez une corde vers un seau. Combien d’essais avant de réussir ?', jeux: [['jeu-pompiers', 'Avec les pompiers'], ['jeu-sante', 'Les gestes qui aident']] });

  /* ════════ 5. LE BATEAU ════════ */
  L.push({ id: 'gilet', lieu: 4, niv: 4, doigts: [0], titre: 'Le bon gilet', ico: ico('gilet', 1.250),
    init: function () { return { g: 0, f: 0, s: 0, o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 700, 0, 'url(#bCiel)') + D.soleil(40, 36) + D.nuage(290, 30, 0.900) + r(-700, 128, 1760, 900, 0, 'url(#bMerV)') + D.rides([[14, 146], [316, 150], [300, 200], [10, 206], [-80, 170], [430, 170]]) + D.voilier(326, 134, 0.500);
      s += t('M104 206V10', 8) + t('M104 206V10', 4.500, '#e8c08a') + p('M98 16Q40 80 34 158H98Z', '#fff', S2) + t('M52 112H98', 3, '#e9573e') + t('M226 206V168H334V206M280 168V206', 3.500);
      s += D.gens(276, 236, 1.720, avec(ADULTE, { gilet: 1, g: 'bas', yeux: -2 }));
      var G = e.g ? a(0, 0, p('M-17-69Q-10-74-6-73L-2-62V-34H-18ZM17-69Q10-74 6-73L2-62V-34H18Z', 'url(#bGilet)', S2) + t('M-16-52H-4M16-52H4', 2.800, '#fff2b0') + (e.f ? r(-5, -47, 10, 6, 1.500, '#2b2a4c', S1) : t('M-3-46l-4 3M3-46l4 3', 2.200)) + (e.s ? t('M0-35Q2-24 0-20M-9-35Q-7-20 0-20T9-35', 3.200, '#2b2a4c') : '')) : '';
      s += a(166, 232, D.gens(0, 0, 1, { peau: PX[0], tif: '#6b4326', haut: '#3f8fd0', bas: '#7d5fc0', ombre: 0, d: e.s ? 'haut' : 'bas' }) + G, 1.300);
      s += p('M-10 214H352Q340 262 296 292H66Q18 262-10 214Z', '#e9573e', S3) + t('M0 226H344', 5, '#fff') + p('M-700 262Q-200 250 0 262T360 262T1060 262V900H-700Z', '#2c92c8') + D.rides([[30, 270, 1.300], [150, 274, 1.300], [270, 270, 1.300], [420, 272, 1.300], [-90, 272, 1.300]]);
      if (e.o.choisir) { s += D.zone('lui', 'Sur l’enfant', 124, 92, 84, 118); if (!e.g) s += tiroir(222) + [['Un gilet trop petit', 0.720], ['Un gilet à sa taille', 1.080], ['Un gilet d’adulte', 1.500]].map(function (q, i) { return D.piece('g' + i, q[0], 66 + i * 114, 259, D.O.gilet(q[1]), 92, 68); }).join(''); }
      return s;
    },
    poser: function (e, q, z, Z) { if (q === 'g0') return 'Trop petit : il ne ferme pas, et il ne le porterait pas assez.'; if (q === 'g2') return 'Trop grand : dans l’eau, il remonterait par-dessus la tête.'; e.g = 1; Z.bruit('pose'); },
    outils: function (e) { return e.o.fermer ? [['f', 'Fermer devant'], ['s', 'Passer la sangle entre les jambes']].filter(function (q) { return !e[q[0]]; }).map(function (q) { return { nom: q[1], f: function (e, Z) { e[q[0]] = 1; Z.bruit('droit'); } }; }) : []; },
    etapes: [{ dit: 'On part en bateau. Quand met-on son gilet ?', pari: ['Avant de partir', 'Quand il y a des vagues'] },
      { dit: 'Trois gilets. Lequel lui va ?', ouvre: 'choisir', si: function (e) { return e.g > 0; }, oui: 'Juste à sa taille.' },
      { dit: 'Il est mis, mais pas encore attaché.', ouvre: 'fermer', si: function (e) { return e.f && e.s; }, oui: 'Bien fermé, il ne remontera pas.' },
      { dit: 'La mer est toute plate. Il a chaud. Peut-il l’enlever ?', choix: ['Non, il le garde sur l’eau', 'Oui, puisque c’est calme'], oui: 'Oui : un gilet ne sert que si on le porte. On ne tombe pas à l’eau en prévenant !', non: 'Dans le coffre, un gilet ne porte personne.' },
      { dit: 'Il y a environ 170 ans, avec quoi faisait-on les gilets des sauveteurs ?', choix: ['Du liège, comme les bouchons', 'Du plastique'], oui: 'Oui ! En 1854, un capitaine anglais, John Ross Ward, coud des bandes de liège sur une toile.', non: 'Le plastique n’existait pas. Cherche dans la nature ce qui flotte très bien.' }],
    retenir: 'Sur un bateau, mon gilet est à ma taille, attaché, et je le garde.',
    cartes: [['Le gilet de liège a-t-il servi ?', 'Oui. En 1861, à Whitby, en Angleterre, un canot de sauveteurs se retourne. Le seul survivant, Henry Freeman, était aussi le seul à porter le nouveau gilet. Après cela, beaucoup l’ont voulu.'], ['Pourquoi le liège flotte-t-il ?', 'C’est une écorce d’arbre pleine de minuscules bulles d’air. Il prend beaucoup de place pour un tout petit poids.'], ['Pourquoi sont-ils orange ?', 'Sur une mer bleue ou grise, l’orange se voit de loin. Des bandes brillantes renvoient aussi la lumière.']],
    methode: 'On se prépare quand tout est calme, pas quand le problème est là.', maison: 'Avec un adulte : dans une bassine, faites flotter un bouchon. Combien de pièces porte-t-il ? Videz-la après.', jeux: [['jeu-matiere', 'Ce qui flotte, ce qui coule'], ['jeu-frise', 'Vois les siècles passer']] });

  var DIRE = [['Je m’appelle Sami', 1, 'Qui'], ['Je suis au port, près du phare', 1, 'Où'], ['Quelqu’un est tombé à l’eau', 1, 'Quoi'], ['J’aime bien les glaces', 0]];
  L.push({ id: 'appel', lieu: 4, niv: 5, doigts: [4], titre: 'Allô, les secours ?', ico: ico('allo', 1.150),
    init: function () { return { n: '', bon: 0, m: [0, 0, 0], l: P.melange([0, 1, 2, 3]), o: {} }; },
    scene: function (e) {
      var s = r(-700, -560, 1760, 1500, 0, '#5e86c9') + r(-700, -560, 1760, 760, 0, '#7fa6de') + D.nuage(-90, 60, 1.300, 0.400) + D.nuage(450, 110, 1.300, 0.400), k;
      if (!e.o.parler) {
        s += r(72, -30, 216, 380, 26, '#2b2a4c', S3) + r(82, 4, 196, 330, 12, '#eaf4ff') + r(92, 10, 176, 42, 10, '#fff', S1) + x(180, 41, 32, e.n || '…', ' fill="' + (e.bon ? '#1f8a4c' : '#2b2a4c') + '"');
        ['1', '2', '3', '4', '5', '6', '7', '8', '9', 'x', '0'].forEach(function (q, i) { k = i % 3; var X = 119 + k * 61, Y = 84 + Math.floor(i / 3) * 59, f = r(X - 29, Y - 26, 58, 53, 14, q === 'x' ? '#ffd9d0' : '#fff', S2) + (q === 'x' ? t('M' + (X - 8) + ' ' + (Y - 8) + 'l16 16m0-16l-16 16', 4, '#c0392b') : x(X, Y + 10, 28, q)); s += e.o.numero && !e.bon ? D.g('k' + q, q === 'x' ? 'Effacer' : q, f) : f; });
        s += a(241, 261, r(-29, -26, 58, 53, 14, e.bon ? '#3dae68' : '#c9d6e6', S2) + a(0, 0, D.R.appel(), 0.860)); s += D.gens(34, 292, 1.200, { peau: PX[0], tif: '#6b4326', haut: '#e9573e', ombre: 0, yeux: 1.500 }) + D.gens(324, 292, 1.450, avec(ADULTE, { yeux: -1.500, ombre: 0, g: 'hanche' }));
        return s;
      }
      s += D.gens(56, 210, 1.300, { peau: PX[0], tif: '#6b4326', haut: '#e9573e', d: 'tel', ombre: 0 }) + D.gens(318, 210, 1.300, { peau: PX[2], tif: '#2b2220', haut: '#2f4a7a', d: 'tel', ombre: 0, coupe: 'chignon' });
      s += D.zone('tel', 'Dire aux secours', 96, 14, 180, 142, p('M108 18H264Q274 18 274 28V136Q274 146 264 146H122L98 164L104 140Q98 144 98 136V28Q98 18 108 18Z', '#fff', S2) + ['Qui ?', 'Où ?', 'Quoi ?'].map(function (q, i) { return r(108, 26 + i * 39, 156, 34, 9, e.m[i] ? '#d3f3d6' : '#f0f4fa', S1) + x(186, 49 + i * 39, 19, q) + (e.m[i] ? D.coche(248, 43 + i * 39, 1, 10) : ''); }).join(''));
      s += tiroir(172) + e.l.map(function (i, k) { return i < 3 && e.m[i] || combien(e.m) === 3 ? '' : D.piece('c' + i, DIRE[i][0], 94 + (k % 2) * 172, 203 + Math.floor(k / 2) * 61, D.fiche(164, 54) + D.ecrit(0, 0, 17, DIRE[i][0], 16), 164, 54); }).join('') + (combien(e.m) === 3 ? D.panneau(180, 234, 280, '« Restez en ligne »', 0, 24) : '');
      return s;
    },
    toucher: (function () { var o = {}; '1234567890x'.split('').forEach(function (q) { o['k' + q] = function (e, Z) { if (e.bon) return; if (q === 'x') { if (e.n) e.n = e.n.slice(0, -1); Z.bruit('enleve'); return; } var m = e.n + q, v = P.appel(m); Z.bruit('pose'); if (v === 'bon') { e.n = m; e.bon = 1; } else if (v === 'non') { e.n = ''; Z.bruit('non'); Z.dire('Ce n’est pas un numéro de secours. Essaie le 112, ou le 196 en mer.'); } else e.n = m; }; }); return o; })(),
    poser: function (e, q, z, Z) { var i = +q.slice(1); if (!DIRE[i][1]) return 'C’est gentil, mais les secours ont besoin de savoir qui, où et quoi.'; e.m[i] = 1; Z.bruit('pose'); if (combien(e.m) < 3) Z.dire('Bien. Que faut-il dire encore ?', 'content'); },
    etapes: [{ dit: 'Quelqu’un est tombé à l’eau ! Connais-tu un numéro pour appeler ?', pari: ['Oui, j’en connais un', 'Pas encore'] },
      { dit: 'Partout en Europe, c’est le 112. En mer, le 196. Compose l’un des deux.', ouvre: 'numero', si: function (e) { return e.bon > 0; }, oui: 'Ça sonne !' },
      { dit: '« Les secours, bonjour ! » Donne ce qui est utile : qui, où, quoi.', ouvre: 'parler', si: function (e) { return combien(e.m) === 3; }, oui: 'Ils savent tout : les secours partent.' },
      { dit: 'Tu as tout dit. Est-ce que tu raccroches ?', choix: ['Non, j’attends qu’on me le dise', 'Oui, tout de suite'], oui: 'Oui ! Au téléphone, ils peuvent encore t’aider et te poser des questions.', non: 'Et s’ils n’ont pas bien entendu où tu es ?' },
      { dit: 'Pourquoi un même numéro dans tant de pays ?', choix: ['Pour appeler même en voyage', 'Parce que 112 est joli'], oui: 'Oui ! Les pays d’Europe l’ont décidé ensemble, en 1991.', non: 'Imagine que tu es en vacances loin de chez toi.' }],
    retenir: '112 partout en Europe, 196 en mer : je dis qui, où et quoi.',
    cartes: [['Et le 15 et le 18 ?', 'En France, le 15 appelle le SAMU, les médecins, et le 18 les pompiers. En cas de doute, le 112 marche partout.'], ['Et si l’on n’entend pas ou ne parle pas ?', 'Il y a le 114. On y écrit un message, au lieu de parler.'], ['Peut-on appeler pour s’amuser ?', 'Jamais. Pendant ce temps, quelqu’un qui a vraiment besoin d’aide attend.']],
    methode: 'Qui, où, quoi : trois petites questions, et on a l’essentiel.', maison: 'Avec un adulte, téléphone éteint : jouez à appeler. Dis ton prénom, où tu es, et ce qui se passe.', jeux: [['jeu-pompiers', 'Avec les pompiers'], ['jeu-poste', 'Écrire une adresse']] });

  V.CAS = CAS; V.DIRE = DIRE; V.JOURS = JOURS; V.PARCOURS = PARCOURS;
  V.TOUJOURS = 'Dans l’eau, toujours avec un adulte qui regarde, tout près, sans téléphone. Ce jeu n’apprend pas à nager : cela s’apprend avec un maître-nageur.';
  // le décor au-dessus et au-dessous de la scène : il ne se voit que sur un téléphone tenu debout
  V.MARGES = { main: ['large', 'fond'], seul: ['large', 'fond'], bain: ['etagere', 'tapis'], flotte: ['etagere', 'table'], petit: ['ciel', 'dalles'], etoile: ['dalles', 'fond'], garde: ['pre', 'dalles'], nager: ['dalles', 'dalles'], drapeaux: ['ciel', 'sable'], ou: ['large', 'sable'], courant: ['large', 'sable'], riviere: ['pre', 'pre'], secours: ['ciel', 'fond'], gilet: ['ciel', 'fond'], appel: ['ciel', 'ciel'] };
  V.un = function (id) { return L.filter(function (q) { return q.id === id; })[0]; };
  R.Eaux = V; if (typeof module !== 'undefined' && module.exports) module.exports = V;
})(typeof window !== 'undefined' ? window : globalThis);
