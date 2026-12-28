// Le microscope magique : les missions. Tout ce qui est enseigné est écrit ici, pour être relu d'un seul coup d'œil
// et vérifié par « node verifier.js ». Les sortes de manches :
//   choix      { texte, sujet, bon, faux:[…], fait }        une seule bonne carte (dessins, ou mots si o.mots)
//   tri        { texte, id, mot, bon, fait }                bon = l'identifiant d'un bac de la mission
//   ordre      { texte, suite:[…], fait }                   les cartes arrivent mélangées
//   loupe      { texte, cible, autres:[…], fait }           promener la loupe jusqu'à la petite bête
//   plongee    { texte, monde, de, a, cible | bon+faux, fait }   zoomer de « de » à « a » (µm de large), puis toucher ou répondre
//   suivre     { texte, qui, allure, fait }                 garder le doigt sur l'habitant qui nage
//   nettete    { texte, vue, fait }                         tourner la molette jusqu'à voir net
//   vivier     { texte, champ, cible, autres:[…], fait }    toucher le bon habitant dans la goutte
//   microscope { texte, prep, fait }                        ×4, ×10, ×40, et la netteté à chaque fois
//   lame       { texte, prep, ordre:[…], leurre, fait }     préparer la lame, geste après geste
//   planche    { texte, cible, fait }                       toucher une partie de la cellule
//   echelle    { texte, id, taille, fait }                  placer un objet entre deux graduations ; entiers : de 10 m à 1 mm, puis « plus petit »
// Une mission est gagnée après « but » manches réussies du premier coup ; une manche ratée est expliquée, puis revient plus tard.
(function (racine) {
  'use strict';
  function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
  function tire(a, n) { return melange(a).slice(0, n); }
  function au(n) { return Math.floor(Math.random() * n); }
  function sans(a, x) { return a.filter(function (y) { return y !== x; }); }
  function avec(m, o) { if (o) for (var k in o) m[k] = o[k]; return m; }
  function q(texte, sujet, bon, faux, fait, o) { return avec({ type: 'choix', texte: texte, sujet: sujet, bon: bon, faux: faux, fait: fait }, o); }
  function mots(texte, sujet, bon, faux, fait, o) { return q(texte, sujet, bon, faux, fait, avec({ mots: true }, o)); }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }

  /* les noms de tout ce qui se montre sur une carte */
  var NOMS = {
    feuille: 'la feuille', plume: 'la plume', orange: 'l’orange', sucre: 'le sucre', tissu: 'le tee-shirt', papillon: 'le papillon', fraise: 'la fraise', pain: 'le pain',
    arbre: 'l’arbre', chat: 'le chat', fourmi: 'la fourmi', coccinelle: 'la coccinelle', chenille: 'la chenille', araignee: 'l’araignée', escargot: 'l’escargot', rosee: 'la goutte d’eau',
    ballon: 'le ballon', pomme: 'la pomme', elephant: 'l’éléphant', maison: 'la maison',
    paramecie: 'la paramécie', amibe: 'l’amibe', rotifere: 'le rotifère', vorticelle: 'la vorticelle', daphnie: 'la daphnie', cyclope: 'le cyclope', hydre: 'l’hydre', euglene: 'l’euglène', diatomee: 'la diatomée', closterie: 'la clostérie', tardigrade: 'le tardigrade', spirogyre: 'la spirogyre',
    nervures: 'les nervures', cellules: 'les cellules', chloroplastes: 'les grains verts', mareloin: 'la mare', goutte: 'la goutte',
    levure: 'la levure', yaourt: 'les bactéries du yaourt', moisissure: 'la moisissure', sel: 'le sel', flocon: 'le flocon', pollen: 'le pollen'
  };
  // les vraies tailles, en micromètres (1000 µm = 1 mm) : longueur ou hauteur ordinaire
  var TAILLES = {
    arbre: 1e7, maison: 8e6, elephant: 3e6, chat: 5e5, ballon: 2.2e5, pomme: 8e4, fraise: 3e4, coccinelle: 7000, fourmi: 5000, daphnie: 2000,
    amibe: 400, rotifere: 350, sel: 300, paramecie: 200, cellules: 50, pollen: 30, levure: 5, chloroplastes: 5, yaourt: 2
  };

  /* ═════════════ 4 ANS ═════════════ */
  var BESTIOLES = {
    fourmi: 'Voilà la fourmi ! Elle a six pattes.', coccinelle: 'Voilà la coccinelle ! Elle a six pattes.', chenille: 'Voilà la chenille ! Un jour, elle sera papillon.',
    araignee: 'Voilà l’araignée ! Elle a huit pattes.', escargot: 'Voilà l’escargot ! Il porte sa coquille sur son dos.', rosee: 'Voilà la goutte d’eau ! Elle brille dans l’herbe.'
  };
  var GROSPLAN = {   // la vue de près, et ce qu'on y voit
    plume: 'Une tige et plein de petits fils accrochés : c’est la plume.', orange: 'Une peau pleine de petits creux : c’est l’orange.', sucre: 'Des cristaux qui brillent : c’est le sucre.',
    tissu: 'Des fils croisés, dessus, dessous : c’est le tee-shirt.', papillon: 'Des écailles rangées comme sur un toit : c’est l’aile du papillon.', fraise: 'Des petits grains sur du rouge : c’est la fraise.',
    pain: 'Des trous laissés par des bulles : c’est la mie du pain.', feuille: 'Des lignes claires, les nervures : c’est la feuille.'
  };
  var OBJETS = Object.keys(GROSPLAN);
  function vueDe(o) { return o === 'feuille' ? 'vue:nervures' : 'vue:' + o; }   // « vue: » = l'image de près, quand le même mot désigne aussi l'objet
  var GENRE = { fourmi: 'e', pomme: 'e', maison: 'e', coccinelle: 'e', fraise: 'e', paramecie: 'e', chat: '', arbre: '', ballon: '', elephant: '' };
  function plus(id, t) { return maj(NOMS[id]) + ' est ' + (GENRE[id] ? 'la' : 'le') + ' plus ' + t + GENRE[id]; }
  function rang4(a, b, c) { return { type: 'ordre', texte: 'Range du plus petit au plus grand.', suite: [a === 'paramecie' ? 'vue:' + a : a, b, c], fait: plus(a, 'petit') + '. ' + plus(c, 'grand') + '.' }; }
  var NAGE = {
    paramecie: 'La paramécie nage avec ses cils : des petits poils qui rament.', daphnie: 'La daphnie avance par petits bonds.',
    rotifere: 'Le rotifère a deux couronnes de cils. On dirait des roues !', euglene: 'L’euglène nage grâce à son long fil.'
  };
  var NETTES = { plume: 'C’est net ! C’est une plume.', orange: 'C’est net ! C’est une peau d’orange.', papillon: 'C’est net ! C’est une aile de papillon.', fraise: 'C’est net ! C’est une fraise.', tissu: 'C’est net ! Ce sont des fils de tissu.',
    flocon: 'C’est net ! C’est un flocon : il a six branches.', sel: 'C’est net ! C’est du sel : des petits cubes.', daphnie: 'C’est net ! C’est une daphnie. Elle vit dans la mare.', cellules: 'C’est net ! Ce sont des cellules de feuille.' };
  // les trois champs où l'on observe la goutte : largeur vue et longueur des habitants, en micromètres
  var CHAMPS = {
    large: { champ: 6000, qui: { daphnie: 2000, cyclope: 1500, hydre: 2600 } },
    moyen: { champ: 1100, qui: { paramecie: 220, amibe: 400, rotifere: 350, vorticelle: 280, spirogyre: 40 } },
    fin: { champ: 320, qui: { euglene: 55, diatomee: 75, closterie: 160 } }
  };
  function champDe(id) { return Object.keys(CHAMPS).filter(function (c) { return CHAMPS[c].qui[id]; })[0]; }
  function vivier(id, texte, fait) { var c = champDe(id); return { type: 'vivier', texte: texte, champ: c, cible: id, autres: sans(Object.keys(CHAMPS[c].qui), id), fait: fait }; }
  var HABITANTS = {
    paramecie: 'La paramécie a des petits poils tout autour.', amibe: 'L’amibe change tout le temps de forme.', rotifere: 'Le rotifère a deux petites roues de cils sur la tête.', vorticelle: 'La vorticelle est une clochette sur une tige.',
    daphnie: 'La daphnie a un gros œil noir.', cyclope: 'Le cyclope a un seul œil, tout rouge.', hydre: 'L’hydre a de longs bras pour attraper à manger.', euglene: 'L’euglène est verte, avec un point rouge.', diatomee: 'La diatomée est une algue dans une coque de verre.', closterie: 'La clostérie est une algue en forme de lune.'
  };
  // à 4 ans, un nom savant ne dit rien : la consigne décrit toujours l'habitant à trouver
  var PORTRAITS = { paramecie: 'elle a la forme d’une semelle', amibe: 'une tache qui change de forme', rotifere: 'il a deux petites roues sur la tête', vorticelle: 'une clochette sur une tige', daphnie: 'elle a un gros œil noir', cyclope: 'il a un seul œil, tout rouge',
    hydre: 'elle a de longs bras', euglene: 'elle est verte, avec un point rouge', diatomee: 'un petit bateau doré', closterie: 'une lune toute verte' };
  function voir4(id, bon, fait) { return { type: 'tri', texte: 'Tes yeux suffisent, ou il faut le microscope ?', id: id, mot: maj(NOMS[id.replace('vue:', '')]), bon: bon, fait: fait }; }
  function voyage4(s, fait) { return { type: 'ordre', texte: 'On plonge ! Range du plus grand au plus petit.', suite: s, fait: fait }; }

  var ANS4 = [
    { id: 'loupe', titre: 'La loupe', icone: 'loupe', but: 4, bilan: 'La loupe grossit l’image. La petite bête, elle, reste petite.',
      manches: function () { return Object.keys(BESTIOLES).map(function (b) { return { type: 'loupe', texte: 'Trouve ' + NOMS[b] + ' avec la loupe.', cible: b, autres: sans(Object.keys(BESTIOLES), b), fait: BESTIOLES[b] }; }); } },
    { id: 'grosplan', titre: 'Le gros plan', icone: 'vue:orange', but: 5, bilan: 'De tout près, chaque chose a son dessin à elle.',
      manches: function () { return OBJETS.map(function (o) { return q('On regarde de tout près. Qu’est-ce que c’est ?', vueDe(o), o, sans(OBJETS, o), GROSPLAN[o], { sansNom: true }); }); } },
    { id: 'tailles', titre: 'Petit ou grand', icone: 'fourmi', but: 4, bilan: 'Une fourmi, une pomme, une maison : du plus petit au plus grand.',
      manches: function () { return [rang4('fourmi', 'pomme', 'maison'), rang4('coccinelle', 'chat', 'arbre'), rang4('fraise', 'ballon', 'elephant'), rang4('fourmi', 'chat', 'elephant'), rang4('coccinelle', 'pomme', 'arbre'), rang4('paramecie', 'fourmi', 'chat'), rang4('paramecie', 'fraise', 'maison')]; } },
    { id: 'plongee', titre: 'Plonge dans la feuille', icone: 'feuille', but: 4, ordonne: true, bilan: 'Dans la feuille, il y a des nervures. Et partout, des cellules avec des grains verts.',
      manches: function () { return [
        { type: 'plongee', monde: 'feuille', de: 300000, a: 62000, texte: 'Appuie pour plonger. Puis touche la ligne claire de la feuille.', cible: 'nervure', fait: 'C’est une nervure. Elle porte l’eau dans la feuille.' },
        { type: 'plongee', monde: 'feuille', de: 62000, a: 8000, texte: 'Plonge encore ! Puis touche une nervure.', cible: 'nervure', fait: 'Les petites nervures font comme un filet.' },
        { type: 'plongee', monde: 'feuille', de: 8000, a: 190, texte: 'Plonge très loin ! Puis touche une petite case.', cible: 'cellule', fait: 'Ces petites cases sont des cellules. La feuille en a des millions !' },
        { type: 'plongee', monde: 'feuille', de: 190, a: 60, texte: 'Plonge dans la cellule ! Puis touche un grain vert.', cible: 'chloroplaste', fait: 'Ce sont ces petits grains qui rendent la feuille verte.' }]; } },
    { id: 'suivre', titre: 'Suis la paramécie', icone: 'vue:paramecie', but: 3, ordonne: true, bilan: 'Dans une goutte de mare, des êtres minuscules nagent sans arrêt.',
      manches: function () { var l = melange(['daphnie', 'rotifere', 'euglene']); return [['paramecie', 1], [l[0], 1.1], ['paramecie', 1.5], [l[1], 1.3], [l[2], 1.3]].map(function (x) { return { type: 'suivre', texte: 'Garde ton doigt sur ' + NOMS[x[0]] + ' !', qui: x[0], allure: x[1], fait: NAGE[x[0]] }; }); } },
    { id: 'nettete', titre: 'Flou ou net', icone: 'microscope', but: 4, bilan: 'Au microscope, on tourne une molette pour voir bien net.',
      manches: function () { return Object.keys(NETTES).map(function (v) { return { type: 'nettete', texte: 'Tout est flou ! Tourne la molette pour voir net.', vue: v, fait: NETTES[v] }; }); } },
    { id: 'habitants', titre: 'Dans la goutte', icone: 'vue:daphnie', but: 5, bilan: 'Une seule goutte de mare peut cacher beaucoup d’habitants.',
      manches: function () { return Object.keys(HABITANTS).map(function (h) { return vivier(h, 'Touche ' + NOMS[h] + ' : ' + PORTRAITS[h] + '.', HABITANTS[h]); }); } },
    { id: 'yeux', titre: 'Mes yeux ou le microscope', icone: 'oeil', but: 6, bilan: 'Le monde est plein de choses trop petites pour nos yeux.', bacs: [{ id: 'oeil', nom: 'Mes yeux', icone: 'oeil' }, { id: 'microscope', nom: 'Le microscope', icone: 'microscope' }],
      manches: function () { return ['chat', 'pomme', 'arbre', 'ballon', 'maison'].map(function (x) { return voir4(x, 'oeil', maj(NOMS[x]) + ' est assez ' + (GENRE[x] ? 'grande' : 'grand') + ' : tes yeux suffisent.'); }).concat([
        voir4('vue:cellules', 'microscope', 'Les cellules sont trop petites : il faut le microscope.'), voir4('vue:levure', 'microscope', 'La levure est trop petite : il faut le microscope.'), voir4('vue:yaourt', 'microscope', 'Les bactéries sont minuscules : il faut le microscope.'), voir4('vue:euglene', 'microscope', 'L’euglène est trop petite : il faut le microscope.'), voir4('vue:diatomee', 'microscope', 'La diatomée est trop petite : il faut le microscope.')]); } },
    { id: 'depres', titre: 'Vu de tout près', icone: 'vue:papillon', but: 5, bilan: 'Les ailes du papillon sont couvertes d’écailles, et la peau d’orange de petits creux.',
      manches: function () { return OBJETS.map(function (o) { return q('Où est ' + (o === 'papillon' ? 'l’aile du papillon' : NOMS[o]) + ', vu' + ({ plume: 'e', orange: 'e', fraise: 'e', feuille: 'e', papillon: 'e' }[o] || '') + ' de tout près ?', o, vueDe(o), sans(OBJETS, o).map(vueDe), GROSPLAN[o], { muet: true }); }); } },
    { id: 'voyage', titre: 'Le grand voyage', icone: 'vue:cellules', but: 4, bilan: 'Plus on plonge, plus on découvre des choses petites.',
      manches: function () { return [voyage4(['feuille', 'vue:nervures', 'vue:cellules'], 'La feuille, puis ses nervures, puis ses cellules.'), voyage4(['vue:mareloin', 'vue:goutte', 'vue:paramecie'], 'La mare, puis une goutte, puis la paramécie dans la goutte.'), voyage4(['arbre', 'feuille', 'vue:cellules'], 'L’arbre, puis sa feuille, puis les cellules de la feuille.'),
        voyage4(['feuille', 'vue:cellules', 'vue:chloroplastes'], 'La feuille, puis ses cellules, puis les grains verts des cellules.'), voyage4(['vue:mareloin', 'vue:goutte', 'vue:euglene'], 'La mare, puis une goutte, puis l’euglène dans la goutte.')]; } }
  ];

  /* ═════════════ 7 ANS ═════════════ */
  function outil(id, mot, bon, fait) { return { type: 'tri', texte: 'Quel est l’instrument le plus simple qui suffit pour voir…', id: id, mot: mot, bon: bon, fait: fait }; }
  var RECETTE = 'Prépare la lame, geste après geste. L’échantillon s’étale dans une goutte, sur le verre, et la lamelle recouvre tout.';
  var INDICES = {   // ce que dit l'habitant, et ce qu'on retient
    paramecie: ['J’ai une forme de semelle et des cils tout autour. Qui suis-je ?', 'Tout son corps est une seule cellule. Il tient 5 paramécies, bout à bout, dans 1 mm.'],
    amibe: ['Je n’ai pas de forme fixe : je m’étire pour avancer. Qui suis-je ?', 'L’amibe n’a qu’une seule cellule. Elle s’étire et entoure ce qu’elle mange.'],
    rotifere: ['Mes deux couronnes de cils ont l’air de roues qui tournent. Qui suis-je ?', 'Le rotifère est un animal fait de nombreuses cellules, et pourtant il mesure moins d’un millimètre.'],
    vorticelle: ['Je suis une clochette. Ma tige se replie comme un ressort. Qui suis-je ?', 'La vorticelle n’a qu’une cellule. Ses cils attirent la nourriture vers elle.'],
    spirogyre: ['Je suis un long fil, avec un ruban vert en spirale. Qui suis-je ?', 'La spirogyre est une algue. Ses cellules sont posées bout à bout.'],
    daphnie: ['On m’appelle « puce d’eau », mais je suis un crustacé. J’ai un gros œil noir. Qui suis-je ?', 'La daphnie mesure environ 2 mm. Elle est de la famille des crustacés, comme la crevette.'],
    cyclope: ['J’ai un seul œil, rouge, et je porte mes œufs dans deux sacs. Qui suis-je ?', 'Le cyclope est un petit crustacé. Seules les femelles portent des sacs d’œufs.'],
    hydre: ['J’attrape mes proies avec mes tentacules. Qui suis-je ?', 'L’hydre est un animal. Un bourgeon peut pousser sur son corps et devenir une autre hydre.'],
    euglene: ['Je suis verte, avec un point rouge et un long fil pour nager. Qui suis-je ?', 'L’euglène n’a qu’une cellule. Son point rouge l’aide à nager vers la lumière.'],
    diatomee: ['Je suis une algue dorée, dans une boîte de verre en forme de bateau. Qui suis-je ?', 'La coque de la diatomée est en silice, la matière du verre.'],
    closterie: ['Je suis une algue verte, courbée comme un croissant de lune. Qui suis-je ?', 'La clostérie n’a qu’une cellule, avec un grand chloroplaste de chaque côté.']
  };
  function produit(ob) { var p = 10 * ob, f = [10 + ob, ob, p * 10, p + 10]; return mots('L’oculaire grossit 10 fois et l’objectif ' + ob + ' fois. Combien de fois en tout ?', 'microscope', p + ' fois', sans(f, p).map(function (x) { return x + ' fois'; }), 'On multiplie : 10 × ' + ob + ' = ' + p + '. L’image est grossie ' + p + ' fois.', { sansNom: true }); }
  function range7(id, mot, bon, fait) { return { type: 'tri', texte: 'Dans quelle famille ?', id: id, mot: mot, bon: bon, fait: fait }; }
  // En nombres entiers seulement : sous le millimètre, on dit combien il en tient dans 1 mm. Les nombres à virgule sont dans grands.js.
  function place(id, texte, fait, rang) { return { type: 'echelle', texte: texte + (rang ? ' Où placer ' + (id === 'vue:sel' ? 'un seul grain' : 'une seule') + ' ?' : ' Où est sa place ?'), id: id, taille: TAILLES[id.replace('vue:', '')], fait: fait, entiers: true, rang: rang }; }
  var MESURE = { yaourt: ['bactérie', '500 dans 1 mm'], levure: ['levure', '200 dans 1 mm'], cellules: ['cellule', '20 dans 1 mm'], paramecie: ['paramécie', '5 dans 1 mm'], daphnie: ['daphnie', '2 mm'], coccinelle: ['coccinelle', '7 mm'], pomme: ['pomme', '8 cm'] };
  function rang7() {
    var l = Object.keys(MESURE), s;
    do { s = tire(l, 4).sort(function (a, b) { return TAILLES[a] - TAILLES[b]; }); } while (s.indexOf('yaourt') < 0 && s.indexOf('levure') < 0 || s.indexOf('daphnie') >= 0 && s.indexOf('coccinelle') >= 0);
    var leg = {}; s.forEach(function (x) { leg[carte7(x)] = maj(MESURE[x][0]) + ' : ' + MESURE[x][1]; });
    return { type: 'ordre', texte: 'Range du plus petit au plus grand.', suite: s.map(carte7), legendes: leg, fait: 'Plus il en tient dans 1 mm, plus c’est petit.' };
  }
  function carte7(x) { return x === 'pomme' || x === 'coccinelle' ? x : 'vue:' + x; }

  var ANS7 = [
    { id: 'instrument', titre: 'Le bon instrument', icone: 'loupe', but: 7, bilan: 'L’œil suffit pour ce qui est assez grand. Pour les détails, il y a la loupe ; pour plus petit encore, le microscope.',
      bacs: [{ id: 'oeil', nom: 'L’œil', icone: 'oeil' }, { id: 'loupe', nom: 'La loupe', icone: 'loupe' }, { id: 'microscope', nom: 'Le microscope', icone: 'microscope' }],
      manches: function () { return [
        outil('coccinelle', 'une coccinelle (7 mm)', 'oeil', '7 mm, c’est assez grand : l’œil suffit.'), outil('feuille', 'la forme d’une feuille d’arbre', 'oeil', 'Une feuille mesure plusieurs centimètres : l’œil suffit.'), outil('fraise', 'une fraise (3 cm)', 'oeil', '3 cm, c’est assez grand : l’œil suffit.'), outil('chat', 'un chat (50 cm)', 'oeil', '50 cm, c’est bien assez grand : l’œil suffit.'),
        outil('vue:sel', 'la forme d’un grain de sel (3 dans 1 mm)', 'loupe', 'À l’œil, le grain de sel n’est qu’un point. La loupe montre que c’est un petit cube.'), outil('fourmi', 'les yeux d’une fourmi (3 dans 1 mm)', 'loupe', 'Les yeux d’une fourmi sont des détails : la loupe suffit à les grossir.'), outil('coccinelle', 'les griffes d’une coccinelle (5 dans 1 mm)', 'loupe', 'Ces griffes sont trop fines pour l’œil seul, mais la loupe suffit.'),
        outil('vue:cellules', 'les cellules d’une feuille (20 dans 1 mm)', 'microscope', '20 cellules dans 1 mm, c’est trop petit pour la loupe : il faut le microscope.'), outil('vue:levure', 'la levure du pain (200 dans 1 mm)', 'microscope', '200 levures dans 1 mm, c’est bien trop petit pour la loupe : il faut le microscope.'), outil('vue:yaourt', 'les bactéries du yaourt (500 dans 1 mm)', 'microscope', 'Une bactérie est encore plus petite qu’une levure : il faut le microscope.'), outil('vue:pollen', 'les piquants d’un grain de pollen (30 dans 1 mm)', 'microscope', 'Un grain de pollen est minuscule, et ses piquants plus encore : il faut le microscope.')]; } },
    { id: 'lame', titre: 'Prépare ta lame', icone: 'lame', but: 4, ordonne: true, bilan: 'Lame, goutte d’eau, échantillon très mince, lamelle : la lumière peut traverser la préparation.',
      manches: function () {
        var P = melange([
          { type: 'lame', prep: 'oignon', texte: 'Peau d’oignon. ' + RECETTE, ordre: ['lame', 'eau', 'peau', 'lamelle', 'platine'], leurre: 'oignon', fait: 'La lame est prête ! La peau d’oignon est si mince que la lumière la traverse.' },
          { type: 'lame', prep: 'elodee', texte: 'Feuille d’élodée, une plante d’eau. ' + RECETTE, ordre: ['lame', 'eau', 'bout', 'lamelle', 'platine'], leurre: 'oignon', fait: 'La lame est prête ! La feuille d’élodée n’a que deux couches de cellules : la lumière la traverse.' },
          { type: 'lame', prep: 'mare', texte: 'Eau de mare. La goutte se pose sur le verre, puis la lamelle la recouvre. Prépare la lame, geste après geste.', ordre: ['lame', 'eaumare', 'lamelle', 'platine'], leurre: 'eau', fait: 'La lame est prête ! Les habitants de la goutte sont à l’étroit sous la lamelle : on peut les observer.' }]);
        var C = melange([
          mots('Pourquoi l’échantillon doit-il être très mince ?', 'peau', 'Pour que la lumière le traverse', ['Pour qu’il pèse moins lourd', 'Pour qu’il sèche plus vite', 'Pour qu’il sente moins fort'], 'La lumière arrive par-dessous. Si l’échantillon est trop épais, on ne voit que du noir.', { sansNom: true }),
          mots('Pourquoi pose-t-on la lamelle en la penchant, tout doucement ?', 'lamelle', 'Pour ne pas enfermer de bulles d’air', ['Pour réchauffer l’eau', 'Pour colorer l’échantillon', 'Pour faire tomber la goutte'], 'Au microscope, une bulle d’air fait un gros rond au bord noir qui gêne la vue. En penchant la lamelle, l’air s’échappe.', { sansNom: true }),
          mots('À quoi sert la goutte d’eau sous la peau d’oignon ?', 'eau', 'À la garder à plat et humide', ['À la faire pousser', 'À la rendre verte', 'À la laver du sel'], 'Dans l’eau, la peau s’étale sans plis et ne se dessèche pas.', { sansNom: true })]);
        return [P[0], C[0], P[1], C[1], P[2], C[2]]; } },
    { id: 'point', titre: 'La mise au point', icone: 'microscope', but: 4, ordonne: true, bilan: 'On commence par le plus petit objectif, puis on grossit. Oculaire × 10 et objectif × 40 : 400 fois plus grand !',
      manches: function () {
        var P = melange([['oignon', 'Bravo ! On voit les cellules de la peau d’oignon, chacune avec son noyau.'], ['elodee', 'Bravo ! On voit les cellules de l’élodée, pleines de chloroplastes verts.'], ['mare', 'Bravo ! À 400 fois, une paramécie remplit presque la moitié de la vue.']].map(function (p) { return { type: 'microscope', prep: p[0], texte: 'À toi de régler le microscope ! Quel objectif prends-tu pour commencer ?', fait: p[1] }; }));
        var C = melange([produit(4), produit(40), mots('On passe de × 10 à × 40. Que devient la zone que l’on voit ?', 'microscope', 'Elle est plus petite', ['Elle est plus grande', 'Elle ne change pas'], 'Plus on grossit, plus la zone observée est petite. C’est pourquoi on cherche d’abord à × 4.', { sansNom: true })]);
        return [P[0], C[0], P[1], C[1], C[2], P[2]]; } },
    { id: 'cellule', titre: 'La cellule végétale', icone: 'vue:plantecellule', but: 6, bilan: 'Une cellule de feuille a une paroi solide, un noyau, une vacuole pleine d’eau et des chloroplastes verts.',
      manches: function () { return [
        { type: 'planche', cible: 'noyau', texte: 'Touche le noyau. Il est rond, et la cellule n’en a qu’un.', fait: 'Le noyau contient le plan de la cellule : c’est lui qui la dirige.' },
        { type: 'planche', cible: 'paroi', texte: 'Touche la paroi, qui entoure la cellule comme un mur.', fait: 'La paroi est solide. Elle donne sa forme à la cellule de plante.' },
        { type: 'planche', cible: 'chloroplaste', texte: 'Touche une partie verte qui capte la lumière.', fait: 'Les chloroplastes captent la lumière. Avec de l’eau et un gaz de l’air, ils fabriquent du sucre pour la plante.' },
        { type: 'planche', cible: 'vacuole', texte: 'Touche la vacuole, une grande poche pleine d’eau.', fait: 'La vacuole bien remplie appuie sur la paroi : la feuille reste ferme. Sans eau, la plante se ramollit.' },
        mots('Qu’est-ce qu’une cellule ?', 'vue:cellules', 'La plus petite brique du vivant', ['Un insecte minuscule', 'Un grain de sable', 'Une goutte d’eau'], 'Tous les êtres vivants sont faits de cellules : une seule, ou des milliards.', { sansNom: true }),
        q('Où vois-tu des cellules de feuille ?', null, 'vue:cellules', ['vue:joue', 'vue:levure', 'vue:yaourt'], 'On les reconnaît à leurs parois et à leurs chloroplastes verts. Les cellules des animaux n’ont ni les unes, ni les autres.', { muet: true, n: 4 }),
        mots('Voici des cellules d’oignon. Pourquoi n’ont-elles pas de chloroplastes ?', 'vue:oignon', 'Elles sont à l’abri de la lumière', ['Elles ont trop froid', 'Elles sont trop grandes', 'Elles n’ont pas de noyau'], 'Les couches de l’oignon sont cachées de la lumière : des chloroplastes n’y serviraient à rien.', { sansNom: true }),
        mots('Qu’est-ce qui rend les feuilles vertes ?', 'feuille', 'Les chloroplastes', ['Les noyaux', 'Les parois', 'L’eau de la vacuole'], 'Les chloroplastes contiennent un colorant vert : la chlorophylle.', { sansNom: true })]; } },
    { id: 'mare', titre: 'Qui vit dans la goutte ?', icone: 'vue:goutte', but: 7, bilan: 'Dans une goutte de mare vivent des animaux, des algues, et des êtres faits d’une seule cellule.',
      manches: function () { return Object.keys(INDICES).map(function (h) { return vivier(h, INDICES[h][0], INDICES[h][1]); }); } },
    { id: 'yaourt', titre: 'Le yaourt et le pain', icone: 'yaourt', but: 6, bilan: 'Des bactéries font le yaourt. La levure fait gonfler le pain. Beaucoup de microbes nous rendent service.',
      manches: function () { return [
        mots('Qui transforme le lait en yaourt ?', 'yaourt', 'Des bactéries', ['Des algues', 'Des cristaux', 'Des paramécies'], 'Deux sortes de bactéries mangent le sucre du lait. Le lait devient acide et s’épaissit.', { sansNom: true }),
        q('Laquelle de ces vues montre un yaourt ?', null, 'vue:yaourt', ['vue:levure', 'vue:moisissure', 'vue:sel'], 'Des bâtonnets, et des petites boules en chaînettes : ce sont les bactéries du yaourt.', { muet: true, n: 4 }),
        q('Laquelle de ces vues montre la levure du pain ?', null, 'vue:levure', ['vue:yaourt', 'vue:moisissure', 'vue:sucre'], 'Des cellules ovales. Sur certaines pousse un bourgeon, qui deviendra une nouvelle levure.', { muet: true, n: 4 }),
        mots('Pourquoi la pâte à pain gonfle-t-elle ?', 'levain', 'La levure y fait des bulles de gaz', ['La farine boit tout le sel', 'La pâte aspire l’air du four', 'L’eau de la pâte gèle'], 'La levure se nourrit des sucres de la farine et rejette un gaz. Ses bulles font les trous de la mie.', { sansNom: true }),
        mots('La levure de boulanger, qu’est-ce que c’est ?', 'vue:levure', 'Un champignon minuscule', ['Un petit animal', 'Une poudre de pierre', 'Une algue verte'], 'La levure est un champignon fait d’une seule cellule. Dix fois plus petite qu’une cellule de feuille !', { sansNom: true }),
        mots('Où la pâte à pain lève-t-elle le plus vite ?', 'levain', 'Dans un endroit tiède', ['Dans le congélateur', 'Dans l’eau bouillante'], 'Au tiède, la levure travaille vite. Le grand froid l’endort, et l’eau bouillante la tue.', { sansNom: true }),
        mots('Est-ce que toutes les bactéries rendent malade ?', 'vue:yaourt', 'Non, beaucoup sont utiles', ['Oui, toutes', 'Oui, sauf celles de la mer'], 'Certaines rendent malade, mais la plupart sont sans danger. Des milliards t’aident à digérer.', { sansNom: true })]; } },
    { id: 'moisi', titre: 'Les moisissures', icone: 'painmoisi', but: 6, bilan: 'La moisissure est un champignon. Ses spores voyagent dans l’air. On ne mange pas un pain moisi.',
      manches: function () { return [
        mots('La moisissure du pain, qu’est-ce que c’est ?', 'painmoisi', 'Un champignon', ['Une plante', 'Un animal', 'De la poussière'], 'C’est un champignon fait de filaments très fins, plus fins qu’un cheveu.', { sansNom: true }),
        q('Laquelle de ces vues montre une moisissure ?', null, 'vue:moisissure', ['vue:levure', 'vue:yaourt', 'vue:cellules'], 'Des filaments qui portent des petits pinceaux chargés de spores : c’est une moisissure.', { muet: true, n: 4 }),
        mots('Comment la moisissure arrive-t-elle sur le pain ?', 'painmoisi', 'Ses spores volent dans l’air', ['Le pain la fabrique en séchant', 'Une fourmi la dessine', 'Elle vient de la lumière'], 'Les spores sont si petites qu’elles flottent dans l’air. S’il fait humide, elles germent sur le pain.', { sansNom: true }),
        mots('Ta tranche de pain a une tache de moisissure. Que fais-tu ?', 'painmoisi', 'Je ne la mange pas', ['Je gratte la tache et je mange', 'Je la fais griller et je mange'], 'Les filaments s’enfoncent dans la mie, même là où l’on ne voit rien. On ne mange pas un pain moisi.', { sansNom: true }),
        mots('Quel aliment fait-on exprès avec une moisissure ?', 'vue:moisissure', 'Le roquefort', ['Le chocolat', 'La compote de pommes', 'Le jus d’orange'], 'Les taches bleues du roquefort sont une moisissure choisie exprès, sans danger.', { sansNom: true }),
        mots('La pénicilline est fabriquée par une moisissure. À quoi sert ce médicament ?', 'vue:moisissure', 'À arrêter des bactéries', ['À faire lever le pain', 'À faire dormir', 'À réparer les os'], 'La pénicilline est un antibiotique : elle soigne des maladies dues à certaines bactéries.', { sansNom: true }),
        mots('Où le pain moisit-il le plus vite ?', 'pain', 'Dans un endroit humide et tiède', ['Dans le congélateur', 'Dans un endroit très sec'], 'La moisissure a besoin d’eau. Au sec ou au congélateur, elle ne pousse presque pas.', { sansNom: true })]; } },
    { id: 'familles', titre: 'Qui est qui ?', icone: 'vue:diatomee', but: 7, bilan: 'La levure et la moisissure sont des champignons, la daphnie est un animal, la diatomée est une algue.',
      bacs: [{ id: 'champignon', nom: 'Champignons', icone: 'vue:moisissure' }, { id: 'animal', nom: 'Animaux', icone: 'vue:daphnie' }, { id: 'algue', nom: 'Algues', icone: 'vue:spirogyre' }],
      manches: function () { return [
        range7('vue:levure', 'La levure du pain', 'champignon', 'La levure est un champignon fait d’une seule cellule.'), range7('painmoisi', 'La moisissure du pain', 'champignon', 'La moisissure est un champignon fait de filaments.'), range7('vue:moisissure', 'Le bleu du roquefort', 'champignon', 'Le bleu du roquefort est une moisissure, donc un champignon.'),
        range7('vue:daphnie', 'La daphnie, un crustacé', 'animal', 'La daphnie est un crustacé, comme la crevette : c’est un animal.'), range7('vue:hydre', 'L’hydre, qui attrape ses proies', 'animal', 'L’hydre chasse avec ses tentacules : c’est un animal.'), range7('vue:rotifere', 'Le rotifère, avec sa bouche et ses mâchoires', 'animal', 'Le rotifère a une bouche, des mâchoires et de nombreuses cellules : c’est un animal.'), range7('vue:tardigrade', 'Le tardigrade, sur ses huit pattes', 'animal', 'Le tardigrade marche sur huit pattes : c’est un animal. Il mesure moins de 1 mm.'),
        range7('vue:diatomee', 'La diatomée, dans sa coque de verre', 'algue', 'La diatomée vit de lumière : c’est une algue faite d’une seule cellule.'), range7('vue:spirogyre', 'La spirogyre, au ruban vert', 'algue', 'Le ruban vert de la spirogyre est un chloroplaste : c’est une algue.'), range7('vue:closterie', 'La clostérie, verte et en croissant', 'algue', 'La clostérie est pleine de chlorophylle : c’est une algue.')]; } },
    { id: 'cristaux', titre: 'Sel, sucre et flocons', icone: 'vue:flocon', but: 6, bilan: 'Le sel fait des cubes. Le cristal de neige a six branches. Un cristal n’est pas vivant.',
      manches: function () { return [
        { gen: function () { var g = 'abc'[au(3)]; return q('Un seul de ces cristaux de neige est vrai. Lequel ?', null, 'vue:flocon6' + g, ['vue:flocon4' + g, 'vue:flocon5' + g, 'vue:flocon8' + g], 'Compte les branches : il y en a six. En gelant, l’eau se range en hexagones, des formes à six côtés.', { muet: true, n: 4 }); }, sorte: 'flocon' },
        q('Quelle est la vraie forme des grains de sel ?', null, 'vue:sel', ['vue:selboules', 'vue:selpointes'], 'Les grains de sel sont des petits cubes : leurs faces sont des carrés, avec des angles bien droits.', { muet: true }),
        mots('Un grain de sel est un petit cube. Combien a-t-il de faces ?', 'vue:sel', '6', ['4', '8', '12'], 'Un cube a 6 faces, comme un dé. Il a aussi 8 sommets et 12 arêtes.', { sansNom: true }),
        q('Laquelle de ces vues montre du sel ?', null, 'vue:sel', ['vue:sucre', 'vue:flocon', 'vue:pollen'], 'Le sel fait des cubes. Le sucre fait des cristaux plus allongés, aux bouts en biais.', { muet: true, n: 4 }),
        mots('Comment obtenir des cristaux de sel avec de l’eau de mer ?', 'eau', 'On laisse l’eau s’évaporer', ['On filtre l’eau dans un tissu', 'On ajoute du sucre', 'On secoue très fort l’eau'], 'L’eau s’en va dans l’air, le sel reste et se range en cristaux. C’est ainsi que l’on récolte le sel marin.', { sansNom: true }),
        mots('Un cristal peut grandir. Est-il vivant ?', 'vue:flocon', 'Non, il n’est pas vivant', ['Oui, puisqu’il grandit', 'Oui, puisqu’il brille'], 'Un cristal grandit quand de la matière vient se ranger dessus. Il n’a pas de cellules : il n’est pas vivant.', { sansNom: true }),
        mots('Combien de branches a un cristal de neige en étoile ?', 'rosee', '6', ['4', '5', '8'], 'Six branches : c’est la façon dont l’eau se range en gelant.', { sansNom: true })]; } },
    { id: 'echelle', titre: 'L’échelle des tailles', icone: 'ballon', but: 7, bilan: 'De la maison à la fourmi, on compte en mètres, en centimètres, en millimètres. Plus petit que 1 mm, c’est le monde du microscope.',
      manches: function () { return [
        place('maison', 'Une maison mesure 8 m.', '8 m, c’est plus que 1 m et moins que 10 m.'), place('elephant', 'Un éléphant mesure 3 m.', '3 m, c’est plus que 1 m et moins que 10 m.'), place('chat', 'Un chat mesure 50 cm.', '50 cm, c’est plus que 10 cm et moins que 1 m, car 1 m = 100 cm.'), place('ballon', 'Un ballon mesure 22 cm.', '22 cm, c’est plus que 10 cm et moins que 1 m, car 1 m = 100 cm.'),
        place('pomme', 'Une pomme mesure 8 cm.', '8 cm, c’est plus que 1 cm et moins que 10 cm.'), place('fraise', 'Une fraise mesure 3 cm.', '3 cm, c’est plus que 1 cm et moins que 10 cm.'), place('coccinelle', 'Une coccinelle mesure 7 mm.', '7 mm, c’est plus que 1 mm et moins que 1 cm, car 1 cm = 10 mm.'), place('fourmi', 'Une fourmi mesure 5 mm.', '5 mm, c’est plus que 1 mm et moins que 1 cm, car 1 cm = 10 mm.'), place('vue:daphnie', 'Une daphnie mesure 2 mm.', '2 mm, c’est plus que 1 mm et moins que 1 cm.'),
        place('vue:sel', '3 grains de sel tiennent côte à côte dans 1 mm.', 'S’il en tient 3 dans 1 mm, un seul est plus petit que 1 mm.', 3), place('vue:paramecie', '5 paramécies tiennent bout à bout dans 1 mm.', 'S’il en tient 5 dans 1 mm, une seule est plus petite que 1 mm.', 5), place('vue:cellules', '20 cellules de feuille tiennent côte à côte dans 1 mm.', 'S’il en tient 20 dans 1 mm, une seule est bien plus petite que 1 mm.', 20)]; } },
    { id: 'calculs', titre: 'Combien dans 1 mm ?', icone: 'vue:paramecie', but: 6, bilan: 'Dans 1 mm, il tient 5 paramécies, 20 cellules ou 500 bactéries. Plus il en tient, plus c’est petit.',
      manches: function () { return [
        mots('Dans 1 cm, combien y a-t-il de millimètres ?', 'coccinelle', '10', ['5', '100', '1000'], 'Regarde une règle : d’un centimètre au suivant, on compte 10 millimètres.', { sansNom: true }),
        mots('Dans 1 mètre, combien y a-t-il de centimètres ?', 'chat', '100', ['10', '50', '1000'], '1 m = 100 cm. Deux chats de 50 cm, l’un derrière l’autre, font 1 mètre.', { sansNom: true }),
        mots('La coccinelle mesure 7 mm et la fourmi 5 mm. Combien de plus pour la coccinelle ?', 'fourmi', '2 mm', ['5 mm', '7 mm', '12 mm'], 'De 5 à 7, il y a 2 : la coccinelle a 2 mm de plus.', { sansNom: true }),
        mots('5 daphnies de 2 mm se suivent à la queue leu leu. Quelle longueur ?', 'vue:daphnie', '10 mm', ['7 mm', '5 mm', '20 mm'], '2 + 2 + 2 + 2 + 2 = 10. Et 10 mm font 1 cm.', { sansNom: true }),
        mots('5 paramécies bout à bout font 1 mm. Combien en faut-il pour faire 2 mm ?', 'vue:paramecie', '10', ['5', '7', '20'], '5 pour le premier millimètre, 5 pour le deuxième : 10 en tout.', { sansNom: true }),
        mots('Dans 1 mm, il tient 5 paramécies ou 200 levures. Laquelle est la plus petite ?', 'vue:levure', 'La levure', ['La paramécie', 'Elles sont pareilles'], 'Plus il en tient dans 1 mm, plus chacune est petite.', { sansNom: true }),
        { gen: rang7, sorte: 'rang7' }, { gen: rang7, sorte: 'rang7' }, { gen: rang7, sorte: 'rang7' }]; } },
    { id: 'voyage7', titre: 'Le grand voyage', icone: 'vue:mareloin', but: 5, ordonne: true, bilan: 'De la mare à la bactérie, l’image a grossi 20 000 fois. Tu connais maintenant le monde invisible !',
      manches: function () { return [
        { type: 'plongee', monde: 'mare', de: 1200000, a: 30000, texte: 'Plonge vers le nénuphar, puis touche une goutte posée sur la feuille.', cible: 'goutte', fait: 'Cette goutte mesure 5 mm. Elle est pleine de vie !' },
        { type: 'plongee', monde: 'mare', de: 30000, a: 5000, texte: 'Plonge dans la goutte. La vue mesure alors 5 mm de large. Combien mesure la daphnie de gauche ?', bon: 'entre 1 et 2 mm', faux: ['entre 1 et 2 cm', '5 mm'], fait: 'Trois daphnies comme elle tiendraient dans les 5 mm de la vue : elle mesure entre 1 et 2 mm.' },
        { type: 'plongee', monde: 'mare', de: 5000, a: 620, texte: 'Plonge encore, puis touche une paramécie. Pense à sa forme et à ses cils.', cible: 'paramecie', fait: 'La paramécie est là, tout entière en une seule cellule !' },
        { type: 'plongee', monde: 'mare', de: 620, a: 210, texte: 'Plonge toujours, puis touche une algue dorée à la coque de verre.', cible: 'diatomee', fait: 'C’est une diatomée, aussi petite qu’une cellule de feuille.' },
        { type: 'plongee', monde: 'mare', de: 210, a: 60, texte: 'Dernière plongée ! Touche une bactérie, un petit bâtonnet violet.', cible: 'bacterie', fait: 'Une bactérie : 2 millièmes de millimètre ! Le violet est une couleur ajoutée pour mieux la voir.' }]; } }
  ];

  // les légendes de l'exploration libre : [largeur de la vue en µm, ce qu'on voit]
  var LIBRE = {
    feuille: [[130000, 'Des feuilles sur une branche.'], [26000, 'La feuille et ses nervures.'], [3000, 'Le filet des petites nervures : il porte l’eau partout.'], [900, 'De tout petits points : voici les cellules !'], [150, 'Les cellules, serrées comme des briques.'], [0, 'Dans la cellule : le noyau violet et les chloroplastes verts.']],
    mare: [[450000, 'La mare, vue du ciel.'], [60000, 'Une feuille de nénuphar.'], [6500, 'Une goutte d’eau de mare.'], [2200, 'Dans la goutte : des daphnies et un cyclope.'], [330, 'Des paramécies, une amibe, des algues.'], [110, 'Des algues : les diatomées dorées et les euglènes vertes.'], [0, 'Des bactéries : 2 millièmes de millimètre.']]
  };

  var api = { 4: ANS4, 7: ANS7, NOMS: NOMS, TAILLES: TAILLES, CHAMPS: CHAMPS, LIBRE: LIBRE, MESURE: MESURE, melange: melange, tire: tire, champDe: champDe, HABITANTS: HABITANTS, HABITANTS4: (function () { var o = { spirogyre: 'La spirogyre est un fil avec un ruban vert.' }; for (var k in HABITANTS) o[k] = HABITANTS[k]; return o; })(), INDICES: INDICES };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Missions = api;
})(typeof window !== 'undefined' ? window : this);
