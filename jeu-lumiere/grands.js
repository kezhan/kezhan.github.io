// Le phare et les ombres : la troisième série, dix défis plus difficiles. Le format est celui de defis.js, avec deux ajouts :
//   - une étape { quiz: réponse, choix: [...], aides: {...} } est une question : le jeu montre les réponses en boutons ;
//   - preparer(d, mots, alea) tire les nombres d'une partie (les textes {mot} sont remplis ensuite par D.tirer).
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) fabrique(require('./defis.js')); else fabrique(racine.Defis);
})(this, function (D) {
  'use strict';
  function pris(t, alea) { return t[Math.floor(alea() * t.length)]; }
  function melange(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var k = Math.floor(alea() * (i + 1)), x = t[i]; t[i] = t[k]; t[k] = x; } return t; }
  function nb(x) { return String(x).replace('.', ','); }
  // trois réponses différentes, dans l'ordre : la bonne et les deux premières erreurs possibles qui conviennent
  function trois(bon, erreurs) {
    var t = [bon]; erreurs.forEach(function (x) { if (t.length < 3 && x > 0 && t.indexOf(x) < 0) t.push(x); });
    return t.sort(function (a, b) { return a - b; });
  }
  function question(e, bon, erreurs, unite, aide) {
    e.quiz = bon + unite; e.choix = trois(bon, erreurs).map(function (x) { return x + unite; }); e.aides = {};
    e.choix.forEach(function (c) { if (c !== e.quiz) e.aides[c] = aide; });
  }

  D['9'] = [
    { type: 'banc', titre: 'Le périscope', dire: 'Dans un périscope, la lumière monte puis repart. Fais-la rebondir sur les deux miroirs, par-dessus le mur.',
      lampe: { x: 80, y: 520, a: 0 }, miroirs: [{ x: 470, y: 520, l: 130, a: 40 }, { x: 520, y: 90, l: 130, a: 60 }], murs: [{ x: 640, y: 290, w: 44, h: 310 }, { x: 250, y: 0, w: 44, h: 400 }], cible: { x: 880, y: 420, r: 34 }, solution: [138.3, 159.6],
      etapes: [{ but: 'lanterne', bravo: 'La lumière est passée par-dessus le mur : c’est ainsi qu’un sous-marin regarde la mer sans sortir de l’eau.', dire: 'Sur un miroir, un autre rayon arrive avec un angle i de {i}°. Quel angle y a-t-il entre le rayon qui arrive et celui qui repart ?' }, {}],
      preparer: function (d, mots, alea) { var i = pris([20, 25, 35, 40], alea); mots.i = i; question(d.etapes[1], 2 * i, [i, 90 - i, 180 - 2 * i], '°', 'Les deux angles, i et r, sont égaux et se touchent. Pour aller d’un rayon à l’autre, on fait i, puis encore r.'); },
      aides: { mur: 'Le rayon s’arrête sur un mur. Règle d’abord le miroir du bas pour viser celui du haut.', defaut: 'Le premier miroir envoie la lumière vers le haut, le second la fait redescendre derrière le mur.' },
      bravo: 'L’angle r est égal à l’angle i : entre les deux rayons, il y a donc deux fois i. Un miroir qu’on tourne un peu fait tourner le rayon deux fois plus.' },

    { type: 'couleurs', mode: 'lampes', titre: 'Mélanger des lumières', dire: 'Trois lampes : une rouge, une verte, une bleue. Lesquelles allumer pour obtenir de la lumière {c1} ?',
      etapes: [{ bravo: '{b1}', dire: 'Et maintenant, pour obtenir de la lumière {c2} ?' }, { bravo: '{b2}', dire: 'Dernier mélange : comment obtenir de la lumière blanche ?' }, { but: 'blanc', paires: ['rouge+vert', 'vert+bleu', 'rouge+vert+bleu'] }],
      preparer: function (d, mots, alea) {
        var noms = { jaune: 'jaune', magenta: 'magenta (un rose vif)', cyan: 'cyan (un bleu-vert clair)' }, dit = { jaune: 'Rouge et vert font du jaune ! Avec la lumière, on ne mélange pas comme avec la peinture.', magenta: 'Rouge et bleu font du magenta.', cyan: 'Vert et bleu font du cyan.' };
        melange(['jaune', 'magenta', 'cyan'], alea).slice(0, 2).forEach(function (b, k) { d.etapes[k].but = b; d.etapes[k].paires = melange(['rouge+vert', 'rouge+bleu', 'vert+bleu'], alea); mots['c' + (k + 1)] = noms[b]; mots['b' + (k + 1)] = dit[b]; });
      },
      aides: { defaut: 'Regarde l’endroit où les taches de lumière se recouvrent : c’est là qu’elles se mélangent.' },
      bravo: 'Rouge, vert et bleu ensemble : la lumière est blanche. Un écran de tablette fait toutes ses couleurs avec de minuscules lampes rouges, vertes et bleues.' },

    { type: 'piece', titre: 'Calculer une ombre', dire: 'Le disque mesure 10 cm et le mur est à 45 cm de la lampe. À quelle distance de la lampe poser le disque pour une ombre de {o1} cm ?',
      objet: 'disque', bouge: 'objet', mesure: true, lampe: 441, pose: 98, cm: 9.8, largeur: 10,
      etapes: [{ bravo: '{e1}', dire: 'Vérifie ton calcul : glisse le disque jusqu’à ce que son ombre mesure {o1} cm.' }, { bravo: 'Le calcul était juste ! La lumière va tout droit : c’est pour cela qu’on peut prévoir la taille de l’ombre.', dire: 'Et pour une ombre de {o2} cm, à quelle distance de la lampe ?' }, { bravo: '{e2}', dire: 'Vérifie encore : fais une ombre de {o2} cm.' }, {}],
      preparer: function (d, mots, alea) {
        var DIST = { 25: 18, 30: 15, 45: 10, 50: 9 };
        melange([25, 30, 45, 50], alea).slice(0, 2).forEach(function (o, k) {
          var q = d.etapes[2 * k], fois = nb(o / 10), bon = DIST[o]; q.but = d.etapes[2 * k + 1].but = o; mots['o' + (k + 1)] = o;
          question(q, bon, [45 - bon, 45 - o, bon + 5, bon * 2], ' cm', 'L’ombre doit être ' + fois + ' fois plus large que le disque. Le mur doit donc être ' + fois + ' fois plus loin de la lampe que le disque.');
          mots['e' + (k + 1)] = 'Oui : ' + o + ' cm, c’est ' + fois + ' fois 10 cm. Le disque se place à 45 ÷ ' + fois + ' = ' + bon + ' cm de la lampe.';
        });
      },
      aides: { petit: 'L’ombre est trop petite. Lis la distance entre la lampe et le disque : elle est trop grande.', grand: 'L’ombre est trop grande. Lis la distance entre la lampe et le disque : elle est trop petite.' },
      bravo: 'Taille de l’ombre ÷ taille de l’objet = distance lampe-mur ÷ distance lampe-objet. Les deux triangles de lumière ont la même forme, l’un est un agrandissement de l’autre.' },

    { type: 'soleil', mode: 'baton', titre: 'L’été et l’hiver', dire: 'Nous sommes le 21 juin. Déplace le Soleil pour que l’ombre du bâton soit la plus courte possible.',
      baton: 42, depart: 8,
      etapes: [{ but: 'courte', decl: 23.44, date: '21 juin', bravo: 'En été, à midi solaire, le Soleil est très haut : l’ombre ne fait même pas la moitié du bâton.', dire: 'Six mois plus tard, le 21 décembre à midi solaire, comment sera l’ombre du même bâton ?' },
        { decl: 23.44, date: '21 juin', quiz: 'Beaucoup plus longue', choix: ['Encore plus courte', 'De la même longueur', 'Beaucoup plus longue'],
          aides: { 'Encore plus courte': 'Pense au Soleil de midi en hiver : est-il plus haut ou plus bas qu’en été ? Plus il est bas, plus l’ombre s’allonge.', 'De la même longueur': 'À midi, la hauteur du Soleil change au fil des saisons. Pense à une promenade de décembre : ton ombre est-elle petite ?' },
          bravo: 'Oui ! En hiver, le Soleil reste bas toute la journée.', dire: 'Vérifie : nous sommes le 21 décembre. Cherche encore l’ombre la plus courte de la journée.' },
        { but: 'courte', decl: -23.44, date: '21 décembre', depart: 9.2, bravo: 'Même à midi, l’ombre est presque trois fois plus longue que le bâton. Et regarde le chemin du Soleil : il est bien plus court.', dire: 'Pourquoi fait-il plus froid chez nous en hiver ?' },
        { decl: -23.44, date: '21 décembre', quiz: 'Le Soleil est plus bas et le jour plus court', choix: ['La Terre est plus loin du Soleil', 'Le Soleil est plus bas et le jour plus court', 'Le Soleil brille moins fort'],
          aides: { 'La Terre est plus loin du Soleil': 'C’est le contraire : début janvier, la Terre est au plus près du Soleil ! Regarde plutôt le chemin du Soleil dans le ciel.', 'Le Soleil brille moins fort': 'Le Soleil brille autant toute l’année, et en Australie c’est l’été en décembre. Regarde plutôt son chemin dans le ciel.' } }],
      preparer: function (d, mots, alea) { d.depart = pris([7.4, 8.2, 9, 15, 15.8, 16.6], alea); d.etapes[2].depart = pris([8.8, 9.4, 14.6, 15.2], alea); d.etapes[1].choix = melange(d.etapes[1].choix, alea); d.etapes[3].choix = melange(d.etapes[3].choix, alea); },
      aides: { courte: 'L’ombre raccourcit quand le Soleil monte. Cherche le point le plus haut de son chemin.' },
      bravo: 'L’axe de la Terre est penché. En hiver, notre moitié de la Terre est inclinée loin du Soleil : ses rayons arrivent rasants, s’étalent sur plus de terrain, et il se couche tôt. Dehors, regarde l’ombre, jamais le Soleil !' },

    { type: 'couleurs', mode: 'filtres', titre: 'Les filtres', dire: 'Le filtre jaune arrête le bleu, le magenta arrête le vert, le cyan arrête le rouge. Lesquels choisir pour ne garder que du {b1} ?',
      etapes: [{ bravo: 'Oui : l’un arrête une couleur, l’autre en arrête une deuxième. Il ne reste que le {b1}.', dire: 'Et pour ne garder que du {b2} ?' }, { bravo: 'Bien vu : il ne reste que le {b2}.', dire: 'Un filtre {f1} ne laisse passer que le {f1}, et un filtre {f2} que le {f2}. On met l’un derrière l’autre : que voit-on sur l’écran ?' }, {}],
      preparer: function (d, mots, alea) {
        melange(['rouge', 'vert', 'bleu'], alea).slice(0, 2).forEach(function (b, k) { d.etapes[k].but = b; d.etapes[k].paires = melange(['jaune+magenta', 'jaune+cyan', 'magenta+cyan'], alea); mots['b' + (k + 1)] = b; });
        var f = melange(['rouge', 'vert', 'bleu'], alea).slice(0, 2), e = d.etapes[2], m = { 'rouge+vert': 'jaune', 'bleu+rouge': 'magenta', 'bleu+vert': 'cyan' }[f.slice().sort().join('+')];
        mots.f1 = f[0]; mots.f2 = f[1]; e.but = 'noir'; e.montre = f.join('+'); e.quiz = 'Du noir'; e.choix = melange(['Du noir', 'Du ' + m, 'Du ' + f[1]], alea); e.aides = {};
        e.aides['Du ' + m] = 'Attention : ici on n’ajoute pas des lumières, on en enlève. Que reste-t-il après le premier filtre ? Et après le second ?';
        e.aides['Du ' + f[1]] = 'Le second filtre laisse passer le ' + f[1] + '… mais le premier l’a déjà arrêté !';
      },
      aides: { defaut: 'Suis les trois traits de couleur : chaque filtre en arrête un. Quels sont les deux qu’il faut arrêter ?' },
      bravo: 'Plus aucune lumière n’arrive : l’écran est noir. Un filtre n’ajoute jamais de couleur, il en enlève. La peinture fait pareil : c’est pour cela que beaucoup de peintures mélangées donnent un brun très sombre.' },

    { type: 'soleil', mode: 'baton', titre: 'Mesurer une tour', dire: 'Le bâton mesure 1 m. Déplace le Soleil pour que son ombre mesure {f} m.',
      baton: 30, tour: 52, depart: 8,
      etapes: [{ but: 'fois', bravo: 'Au même moment, toutes les ombres sont {f} fois plus longues que les objets.', dire: 'À cet instant, l’ombre de la tour mesure {ombre} m. Quelle est la hauteur de la tour ?' }, { bravo: 'Oui : {ombre} ÷ {f} = {h} m. On mesure une tour sans y monter !', dire: 'Au même moment encore, un arbre mesure {a} m de haut. Quelle est la longueur de son ombre ?' }, {}],
      preparer: function (d, mots, alea) {
        var f = pris([1.5, 2, 3], alea), h = pris([12, 14, 18, 20], alea), a = pris([4, 6, 8], alea); d.depart = pris([12, 11.4, 12.6], alea);
        d.etapes[0].fois = f; mots.f = nb(f); mots.h = h; mots.a = a; mots.ombre = f * h;
        question(d.etapes[1], h, [f * h - f, f * f * h, h / 2, h + 2].filter(function (x) { return x === Math.round(x); }), ' m', 'Le bâton de 1 m a une ombre de ' + nb(f) + ' m : l’ombre est ' + nb(f) + ' fois plus longue. Pour retrouver la hauteur de la tour, fais le chemin inverse : une division.');
        question(d.etapes[2], f * a, [a + 2, a, a * 4, a / 2], ' m', 'L’ombre est ' + nb(f) + ' fois plus longue que l’objet, pour l’arbre comme pour le bâton.');
      },
      aides: { fois: 'Plus le Soleil est bas, plus l’ombre est longue. Lis la mesure en haut de l’image : il faut {f} m.' },
      bravo: 'On raconte que Thalès, un savant grec, a mesuré ainsi une pyramide d’Égypte il y a 2 600 ans, avec un bâton et deux ombres. Comme lui, regarde l’ombre, jamais le Soleil.' },

    { type: 'lune', titre: 'Les éclipses', eclipse: true, dire: 'Place la Lune pour qu’elle traverse l’ombre de la Terre : c’est une éclipse de Lune.', depart: 60,
      etapes: [{ but: 180, nom: 'éclipse de Lune', bravo: 'La Lune est dans l’ombre de la Terre. Elle devient rouge sombre : un peu de lumière passe par l’air de la Terre, qui laisse surtout passer le rouge.', dire: 'Maintenant, place la Lune pour qu’elle cache le Soleil : c’est une éclipse de Soleil.' },
        { but: 0, nom: 'éclipse de Soleil', bravo: 'La Lune passe devant le Soleil. Sa petite ombre touche un tout petit morceau de la Terre : là, il fait presque nuit en plein jour.', dire: 'La Lune fait le tour de la Terre en un mois. Pourquoi n’y a-t-il pas d’éclipse tous les mois ?' },
        { but: 0, nom: 'éclipse de Soleil', quiz: 'Le chemin de la Lune est penché', choix: ['Le chemin de la Lune est penché', 'La Lune est trop petite', 'Les nuages la cachent'],
          aides: { 'La Lune est trop petite': 'Sa taille ne change pas d’un mois à l’autre. Et vue d’ici, elle paraît aussi grande que le Soleil ! Pense à son chemin.', 'Les nuages la cachent': 'Même sans nuages, il n’y a pas d’éclipse chaque mois. Il faut que les trois soient bien alignés. Pense au chemin de la Lune.' } }],
      preparer: function (d, mots, alea) { d.depart = pris([50, 110, 250, 310], alea); d.etapes[2].choix = melange(d.etapes[2].choix, alea); },
      aides: { 180: 'L’ombre de la Terre part du côté opposé au Soleil. Emmène la Lune dedans.', 0: 'Pour cacher le Soleil, la Lune doit passer entre la Terre et lui.' },
      bravo: 'Le chemin de la Lune est penché de 5° : presque tous les mois, elle passe un peu au-dessus ou un peu au-dessous. Une éclipse de Soleil se regarde seulement avec des lunettes spéciales : ne regarde jamais le Soleil sans elles.' },

    { type: 'soleil', mode: 'cadran', titre: 'Le cadran et la montre', dire: 'Déplace le Soleil pour que le cadran solaire indique {h} h.', depart: 8.5,
      etapes: [{ decl: 23.44, date: 'en été', bravo: 'Le cadran indique {h} h : c’est l’heure du Soleil. Mais une montre dit autre chose !', dire: 'En été, en France, la montre avance d’environ 2 h sur le cadran. Quelle heure indique la montre ?' }, { decl: 23.44, date: 'en été', bravo: 'Oui : {h} + 2 = {m} h. Les pays règlent leurs montres ensemble, et en été on ajoute encore une heure.', dire: 'En hiver, la montre n’avance plus que d’environ 1 h. Il est {m2} h à la montre : quelle heure indique le cadran ?' }, { decl: 23.44 }],
      preparer: function (d, mots, alea) {
        var h = pris([9, 10, 14, 15, 16], alea), m2 = pris([11, 14, 15, 16], alea), e = d.etapes; d.depart = h > 12 ? 8.5 : 15.5; e[0].but = mots.h = h; mots.m = h + 2; mots.m2 = m2;
        question(e[1], h + 2, [h - 2, h], ' h', 'La montre avance : elle indique une heure plus tardive que le cadran. Ajoute l’avance à l’heure du cadran.');
        question(e[2], m2 - 1, [m2 + 1, m2 - 2], ' h', 'Cette fois, on connaît l’heure de la montre. Le cadran est en retard sur elle : enlève l’avance.');
      },
      aides: { cadran: 'Le matin, l’ombre est du côté ouest ; l’après-midi, du côté est. Amène-la sur le trait marqué {h}.' },
      bravo: 'Le Soleil n’est pas au plus haut au même moment à Strasbourg et à Brest : chaque ville avait autrefois son heure à elle. Le train a obligé tout le monde à prendre la même. Et pour lire un cadran, regarde l’ombre, jamais le Soleil !' },

    { type: 'prisme', mode: 'renvoi', titre: 'Le miroir de verre', dire: 'Le prisme peut aussi servir de miroir ! Tourne-le pour que la lumière rebondisse à l’intérieur et sorte vers la lanterne.',
      lampe: { x: 90, y: 330, a: -8 }, prisme: { x: 430, y: 290, c: 190, a: 40 }, cible: { x: 700, y: 480, r: 40 }, solution: 81,
      etapes: [{ but: 'renvoi', bravo: 'La lumière a rebondi dans le verre, sans aucun miroir : c’est la réflexion totale. Et elle ressort blanche, car les couleurs, écartées en entrant, se remettent côte à côte en sortant.', dire: 'Quel objet guide la lumière très loin grâce à ces rebonds à l’intérieur ?' },
        { quiz: 'La fibre optique', choix: ['La fibre optique', 'La vitre de la fenêtre', 'L’ampoule'], aides: { 'La vitre de la fenêtre': 'La vitre laisse la lumière la traverser. Ici, on cherche un objet où la lumière reste enfermée et avance en rebondissant.', 'L’ampoule': 'L’ampoule fabrique de la lumière et l’envoie de tous les côtés. On cherche un objet qui la garde enfermée et la conduit au loin.' } }],
      preparer: function (d, mots, alea) { d.prisme.a = Math.round(25 + alea() * 37); d.etapes[1].choix = melange(d.etapes[1].choix, alea); },
      aides: { lanterne: 'Pour l’instant, la lumière traverse le verre et s’étale en couleurs. Tourne le prisme jusqu’à ce qu’elle rebondisse sur une face, à l’intérieur.', totale: 'La lumière rebondit bien à l’intérieur. Tourne encore tout doucement pour viser la lanterne.' },
      bravo: 'Une fibre optique est un fil de verre fin comme un cheveu. La lumière y rebondit sans sortir et porte des messages jusqu’au fond des mers. Les jumelles aussi utilisent des prismes comme miroirs.' },

    { type: 'banc', titre: 'Quatre miroirs', dire: 'Le grand parcours : quatre rebonds, cinq murs. Conduis la lumière jusqu’à la lanterne de Plume.',
      lampe: { x: 70, y: 530, a: -90 }, miroirs: [{ x: 70, y: 90, l: 120, a: 100 }, { x: 380, y: 470, l: 120, a: 100 }, { x: 620, y: 110, l: 120, a: 100 }, { x: 900, y: 470, l: 120, a: 30 }],
      murs: [{ x: 190, y: 330, w: 34, h: 270 }, { x: 480, y: 0, w: 34, h: 230 }, { x: 470, y: 400, w: 34, h: 200 }, { x: 740, y: 328, w: 34, h: 152 }, { x: 600, y: 400, w: 70, h: 26 }], cible: { x: 640, y: 535, r: 32 }, solution: [160.4, 177.2, 177.9, 109],
      aides: { mur: 'Le rayon s’arrête sur un mur. Règle les miroirs dans l’ordre où la lumière les rencontre.', defaut: 'Un miroir à la fois : chacun doit viser le milieu du suivant. Finis avec le réglage fin.' },
      bravo: 'Quatre rebonds, et à chaque fois r = i. Dans les grands télescopes, les miroirs sont réglés mille fois plus finement que l’épaisseur d’un cheveu. Et souviens-toi : jamais de lumière vive dans les yeux !' }
  ];

  D.COULEURS = {
    noms: ['noir', 'rouge', 'vert', 'jaune', 'bleu', 'magenta', 'cyan', 'blanc'],                    // rang = rouge 1 + vert 2 + bleu 4
    teintes: { noir: '#0b0e22', rouge: '#ff3b30', vert: '#2fd457', jaune: '#ffe23a', bleu: '#3f74ff', magenta: '#ff4fd8', cyan: '#35e0f0', blanc: '#ffffff' }
  };
  function rang(nom) { return D.COULEURS.noms.indexOf(nom); }
  // lampes : les lumières s'ajoutent ; filtres : chacun ne garde que ce qu'il laisse passer d'une lumière blanche
  D.regles.couleurs = function (mode, liste) {
    var r = mode === 'lampes' ? 0 : 7, etapes = [r];
    liste.forEach(function (c) { r = mode === 'lampes' ? r | rang(c) : r & rang(c); etapes.push(r); });
    return { rang: r, nom: D.COULEURS.noms[r], etapes: etapes };
  };
});
