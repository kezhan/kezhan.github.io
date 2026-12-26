// La ferme des quatre saisons : les missions. Tout ce qui est enseigné est écrit ici, pour être relu d'un seul coup d'œil
// et vérifié par « node verifier.js ».
//   manche à choix  : { type:'choix', texte, sujet, bon, faux:[…], fait }      (une seule bonne réponse parmi les cartes)
//   manche à ranger : { type:'tri', texte, id, mot, bon, fait }                 (bon = l'identifiant d'un bac de la mission)
//   manche à ordonner : { type:'ordre', texte, suite:[…], fait }                (les cartes arrivent mélangées)
//   première erreur : l'aide explique sans dire la réponse (champ « aide », ou table PISTES ci-dessous) ; à la deuxième, « fait » la donne.
// Une mission est gagnée après « but » manches réussies du premier coup ; une manche ratée est expliquée, puis revient plus tard.
(function (racine) {
  'use strict';

  var NOMS = {
    vache: 'la vache', veau: 'le veau', cochon: 'le cochon', porcelet: 'le porcelet', mouton: 'le mouton', agneau: 'l’agneau', cheval: 'le cheval', poulain: 'le poulain',
    poule: 'la poule', poussin: 'le poussin', canard: 'le canard', caneton: 'le caneton', chevre: 'la chèvre', chevreau: 'le chevreau', lapin: 'le lapin', lapereau: 'le lapereau',
    abeille: 'l’abeille', chien: 'le chien', renard: 'le renard', mulot: 'le mulot', chouette: 'la chouette', limace: 'la limace', herisson: 'le hérisson', sauterelle: 'la sauterelle',
    lait: 'le lait', oeuf: 'l’œuf', laine: 'la laine', miel: 'le miel', fromage: 'le fromage', pain: 'le pain', farine: 'la farine', beurre: 'le beurre', pull: 'le pull', biberon: 'le biberon de lait', os: 'l’os',
    foin: 'le foin', grains: 'les graines', fleur: 'la fleur', herbe: 'l’herbe', pomme: 'la pomme', poire: 'la poire', cerise: 'la cerise', fraise: 'la fraise', carotte: 'la carotte', salade: 'la salade',
    radis: 'le radis', poireau: 'le poireau', pdt: 'la pomme de terre', tomate: 'la tomate', melon: 'le melon', ble: 'le blé', peche: 'la pêche', raisin: 'le raisin', citrouille: 'la citrouille',
    chataigne: 'la châtaigne', chou: 'le chou', asperge: 'l’asperge', petitspois: 'les petits pois', mais: 'le maïs', tournesol: 'le tournesol', betterave: 'la betterave', endive: 'l’endive',
    graine: 'la graine', pousse: 'la jeune pousse', poulailler: 'le poulailler', etable: 'l’étable', ruche: 'la ruche', niche: 'la niche', mare: 'la mare',
    printemps: 'le printemps', ete: 'l’été', automne: 'l’automne', hiver: 'l’hiver'
  };
  var SAISONS = ['printemps', 'ete', 'automne', 'hiver'];
  var BACS_SAISONS = SAISONS.map(function (s) { return { id: s, nom: NOMS[s].replace(/^l[e’] ?/, ''), icone: s }; });

  function melange(a) { a = a.slice(); for (var i = a.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = a[i]; a[i] = a[j]; a[j] = t; } return a; }
  function tire(a, n) { return melange(a).slice(0, n); }
  function au(n) { return Math.floor(Math.random() * n); }
  function q(texte, sujet, bon, faux, fait, o) { var m = { type: 'choix', texte: texte, sujet: sujet, bon: bon, faux: faux, fait: fait }, k; if (o) for (k in o) m[k] = o[k]; return m; }
  function tri(id, bon, fait, mot, texte) { return { type: 'tri', id: id, bon: bon, fait: fait, mot: mot || NOMS[id], texte: texte }; }
  // deux manches qui se valent : le sort en choisit une à chaque partie (les missions à progression fixe ne sont pas toujours les mêmes)
  function ouBien(a, b) { return { gen: function () { return au(2) ? a : b; }, sorte: 'variante' }; }
  function ordre(texte, suite, fait, o) { var m = { type: 'ordre', texte: texte, suite: suite, fait: fait }, k; if (o) for (k in o) m[k] = o[k]; return m; }

  /* ═════════════ 4 ANS ═════════════ */
  var ANIMAUX = ['vache', 'cochon', 'poule', 'mouton', 'cheval', 'canard', 'chevre', 'lapin'];
  var PORTRAIT = {
    vache: 'La vache est grande. Souvent, elle a des taches et des cornes.', cochon: 'Le cochon a un groin tout rond et la queue en tire-bouchon.', poule: 'La poule a des plumes, un bec et une crête rouge.',
    mouton: 'Le mouton est couvert de laine bouclée.', cheval: 'Le cheval a une crinière et une longue queue.', canard: 'Le canard a un bec plat et des pattes palmées.',
    chevre: 'La chèvre a des cornes et une barbiche.', lapin: 'Le lapin a de longues oreilles.'
  };
  // le petit, puis la phrase qui dit de qui il est le petit
  var PETITS = {
    vache: ['veau', 'du veau', 'Le veau est le petit de la vache.'], poule: ['poussin', 'du poussin', 'Le poussin est le petit de la poule.'],
    mouton: ['agneau', 'de l’agneau', 'L’agneau est le petit de la brebis, la maman mouton.'], cochon: ['porcelet', 'du porcelet', 'Le porcelet est le petit de la truie, la maman cochon.'],
    cheval: ['poulain', 'du poulain', 'Le poulain est le petit de la jument, la maman cheval.'], canard: ['caneton', 'du caneton', 'Le caneton est le petit de la cane, la maman canard.'],
    chevre: ['chevreau', 'du chevreau', 'Le chevreau est le petit de la chèvre.'], lapin: ['lapereau', 'du lapereau', 'Le lapereau est le petit de la lapine, la maman lapin.']
  };
  var REPAS = [
    q('Que mange la vache ?', 'vache', 'foin', ['os', 'biberon', 'miel'], 'La vache mange de l’herbe et du foin.'),
    q('Que mange le cheval ?', 'cheval', 'foin', ['os', 'biberon', 'miel'], 'Le cheval mange de l’herbe et du foin.'),
    q('Que mange le mouton ?', 'mouton', 'foin', ['os', 'biberon', 'miel'], 'Le mouton broute de l’herbe. En hiver, il mange du foin.'),
    q('Que mange la poule ?', 'poule', 'grains', ['os', 'biberon', 'foin'], 'La poule picore des graines, de l’herbe et des petites bêtes.'),
    q('Que mange le canard ?', 'canard', 'grains', ['os', 'biberon', 'miel'], 'Le canard aime les graines.'),
    q('Où l’abeille trouve-t-elle à manger ?', 'abeille', 'fleur', ['os', 'foin', 'biberon'], 'L’abeille boit le nectar des fleurs et mange leur pollen.'),
    q('Que mange le chien ?', 'chien', 'os', ['foin', 'fleur', 'grains'], 'Le chien mange de la viande. Il aime ronger, mais jamais un os cuit : c’est dangereux.'),
    q('Que boit le veau ?', 'veau', 'biberon', ['os', 'miel', 'fleur'], 'Le veau est un bébé : il boit du lait, comme celui de sa maman.')
  ];
  var DONNE = [
    q('Qui donne le lait ?', 'lait', 'vache', ['poule', 'abeille', 'canard'], 'La vache nous donne le lait.'),
    q('Qui pond les œufs ?', 'oeuf', 'poule', ['vache', 'mouton', 'cochon', 'cheval'], 'La poule pond les œufs.'),
    q('Qui donne la laine ?', 'laine', 'mouton', ['vache', 'poule', 'cochon', 'canard'], 'Le mouton nous donne la laine.'),
    q('Qui fabrique le miel ?', 'miel', 'abeille', ['vache', 'poule', 'mouton', 'cochon'], 'Les abeilles fabriquent le miel.'),
    q('Que nous donne la vache ?', 'vache', 'lait', ['oeuf', 'laine', 'miel'], 'La vache nous donne le lait.'),
    q('Que nous donne la poule ?', 'poule', 'oeuf', ['lait', 'laine', 'miel'], 'La poule pond les œufs.'),
    q('Que nous donne le mouton ?', 'mouton', 'laine', ['oeuf', 'miel'], 'Le mouton nous donne la laine.'),
    q('Que nous donne l’abeille ?', 'abeille', 'miel', ['lait', 'laine'], 'Les abeilles fabriquent le miel.'),
    q('Que nous donne la chèvre ?', 'chevre', 'lait', ['oeuf', 'miel'], 'La chèvre donne du lait. On en fait du fromage.')
  ];
  var MAISONS = [
    q('Où dort la poule ?', 'poule', 'poulailler', ['ruche', 'niche', 'mare'], 'La poule dort dans le poulailler.'),
    q('Où dort la vache ?', 'vache', 'etable', ['ruche', 'niche', 'poulailler'], 'La vache dort dans l’étable, surtout en hiver.'),
    q('Où habite l’abeille ?', 'abeille', 'ruche', ['niche', 'etable', 'mare'], 'L’abeille habite dans la ruche. On ne s’en approche qu’avec un adulte.'),
    q('Où dort le chien ?', 'chien', 'niche', ['ruche', 'poulailler', 'mare'], 'Le chien dort dans sa niche. Quand il dort ou qu’il mange, on le laisse tranquille.'),
    q('Où nage le canard ?', 'canard', 'mare', ['ruche', 'niche', 'poulailler'], 'Le canard nage sur la mare. Nous, on va près de l’eau avec un adulte.'),
    q('Qui dort dans le poulailler ?', 'poulailler', 'poule', ['vache', 'abeille', 'chien'], 'La poule dort dans le poulailler.'),
    q('Qui dort dans l’étable ?', 'etable', 'vache', ['poule', 'abeille', 'canard'], 'La vache dort dans l’étable.'),
    q('Qui habite dans la ruche ?', 'ruche', 'abeille', ['vache', 'poule', 'chien', 'canard'], 'L’abeille habite dans la ruche.'),
    q('Qui dort dans la niche ?', 'niche', 'chien', ['vache', 'abeille', 'canard'], 'Le chien dort dans sa niche.'),
    q('Qui nage sur la mare ?', 'mare', 'canard', ['vache', 'abeille', 'poule'], 'Le canard nage sur la mare.')
  ];
  var PANIER = [
    tri('pomme', 'fruits', 'La pomme est un fruit. Elle pousse sur le pommier.'), tri('poire', 'fruits', 'La poire est un fruit. Elle pousse sur le poirier.'),
    tri('cerise', 'fruits', 'La cerise est un fruit. Elle pousse sur le cerisier.'), tri('fraise', 'fruits', 'La fraise est un fruit. Elle pousse sur le fraisier.'),
    tri('carotte', 'legumes', 'La carotte est un légume. Elle pousse dans la terre.'), tri('salade', 'legumes', 'La salade est un légume. On mange ses feuilles.'),
    tri('radis', 'legumes', 'Le radis est un légume. Il pousse dans la terre.'), tri('poireau', 'legumes', 'Le poireau est un légume. On en fait de la soupe.'),
    tri('pdt', 'legumes', 'La pomme de terre est un légume. Elle pousse sous la terre.'),
    tri('oeuf', 'animaux', 'L’œuf vient de la poule.'), tri('lait', 'animaux', 'Le lait vient de la vache.'), tri('miel', 'animaux', 'Le miel vient des abeilles.'), tri('fromage', 'animaux', 'Le fromage est fait avec du lait, et le lait vient d’un animal.')
  ];
  PANIER.forEach(function (m) { m.texte = 'Où ranges-tu ' + m.mot + ' ?'; });
  function saison4(texte, sujet, bon, fait) { return q(texte, sujet, bon, SAISONS.filter(function (s) { return s !== bon; }), fait, { fixe: SAISONS, sansNom: true, n: 4 }); }
  var SAISONS4 = [
    saison4('Le pommier est en fleurs. Quelle saison est-ce ?', 'arbre_printemps', 'printemps', 'Au printemps, le pommier se couvre de fleurs.'),
    saison4('Il fait chaud, les feuilles sont bien vertes. Quelle saison est-ce ?', 'arbre_ete', 'ete', 'En été, il fait chaud et les pommes grossissent.'),
    saison4('Les feuilles tombent, les pommes sont mûres. Quelle saison est-ce ?', 'arbre_automne', 'automne', 'En automne, les feuilles tombent et on cueille les pommes.'),
    saison4('Il neige, l’arbre n’a plus de feuilles. Quelle saison est-ce ?', 'arbre_hiver', 'hiver', 'En hiver, il fait froid. L’arbre se repose.'),
    saison4('Un bonhomme de neige ! Quelle saison est-ce ?', 'bonhomme', 'hiver', 'En hiver, il fait froid et il peut neiger.'),
    saison4('Le blé est doré, on le coupe. Quelle saison est-ce ?', 'moisson', 'ete', 'En été, le blé est mûr. On le coupe : c’est la moisson.'),
    saison4('Les citrouilles sont mûres. Quelle saison est-ce ?', 'citrouille', 'automne', 'On ramasse les citrouilles en automne.'),
    saison4('Les jeunes pousses sortent de terre, les fleurs s’ouvrent. Quelle saison est-ce ?', 'pousse', 'printemps', 'Au printemps, les graines germent et les fleurs s’ouvrent.')
  ];
  var HISTOIRES = [
    ordre('Du blé au pain : touche les images dans l’ordre.', ['ble', 'farine', 'pain'], 'Le blé devient de la farine. Avec la farine, on fait le pain.', { aide: 'Pour faire du pain, il faut de la farine. Et la farine vient d’une plante qui pousse dans les champs.' }),
    ordre('De la vache au fromage : touche les images dans l’ordre.', ['vache', 'lait', 'fromage'], 'La vache donne le lait. Avec le lait, on fait le fromage.', { aide: 'Le fromage est fait avec du lait. Quel animal donne ce lait ?' }),
    ordre('De l’œuf à la poule : touche les images dans l’ordre.', ['oeuf', 'poussin', 'poule'], 'Le poussin sort de l’œuf. Il grandit et devient une poule ou un coq.', { aide: 'Un poussin naît tout petit. Où était-il avant de naître ?' }),
    ordre('De la graine à la carotte : touche les images dans l’ordre.', ['graine', 'pousse', 'carotte'], 'La graine germe, la plante pousse, et voilà une carotte.', { aide: 'Une plante est d’abord toute petite. Que met-on dans la terre au début ?' }),
    ordre('Du mouton au pull : touche les images dans l’ordre.', ['mouton', 'laine', 'pull'], 'On tond la laine du mouton. Avec la laine, on tricote un pull.', { aide: 'Un pull est tricoté avec de la laine. Quel animal la donne ?' })
  ];

  var M4 = [
    { id: 'trouve', titre: 'Qui est-ce ?', icone: 'vache', saison: 'printemps', but: 5, bilan: 'Tu reconnais les animaux de la ferme.',
      manches: function () { return ANIMAUX.map(function (a) { return q('Où est ' + NOMS[a] + ' ?', { mot: NOMS[a] }, a, ANIMAUX.filter(function (x) { return x !== a; }), PORTRAIT[a], { nomme: true, muet: true }); }); } },
    { id: 'bebes', titre: 'Les bébés', icone: 'poussin', saison: 'printemps', but: 5, bilan: 'Chaque bébé a retrouvé sa maman.',
      manches: function () { return ANIMAUX.map(function (a) { return q('Qui est la maman ' + PETITS[a][1] + ' ?', PETITS[a][0], a, ANIMAUX.filter(function (x) { return x !== a; }), PETITS[a][2], { glisse: true }); }); } },
    { id: 'repas', titre: 'À table !', icone: 'foin', saison: 'ete', but: 5, bilan: 'Tous les animaux ont bien mangé.', manches: function () { return REPAS; } },
    { id: 'donne', titre: 'Qui donne quoi ?', icone: 'lait', saison: 'ete', but: 6, bilan: 'Le lait, les œufs, la laine, le miel : tu sais d’où ils viennent.', manches: function () { return DONNE; } },
    { id: 'maisons', titre: 'Chacun chez soi', icone: 'poulailler', saison: 'automne', but: 6, bilan: 'Chaque animal est rentré chez lui.', manches: function () { return MAISONS; } },
    { id: 'panier', titre: 'Le marché', icone: 'pomme', saison: 'automne', but: 8, bilan: 'Les paniers du marché sont bien rangés.',
      bacs: [{ id: 'fruits', nom: 'les fruits', icone: 'pomme' }, { id: 'legumes', nom: 'les légumes', icone: 'carotte' }, { id: 'animaux', nom: 'ça vient d’un animal', icone: 'vache' }], manches: function () { return PANIER; } },
    { id: 'saisons', titre: 'Les quatre saisons', icone: 'arbre_automne', saison: 'hiver', but: 5, bilan: 'Printemps, été, automne, hiver : tu connais les quatre saisons.', manches: function () { return SAISONS4; } },
    { id: 'histoires', titre: 'Du blé au pain', icone: 'pain', saison: 'hiver', but: 4, bilan: 'Tu sais d’où viennent le pain, le fromage et le pull.', manches: function () { return HISTOIRES; } }
  ];

  /* ═════════════ 7 ANS ═════════════ */
  var FAMILLES = [
    q('Comment s’appelle le petit de la vache ?', 'veau', 'le veau', ['le poulain', 'l’agneau', 'le chevreau'], 'Dans la famille de la vache : le taureau, la vache et le veau.'),
    q('Comment s’appelle le petit de la jument ?', 'poulain', 'le poulain', ['le veau', 'le chevreau', 'le porcelet'], 'Dans la famille du cheval : l’étalon, la jument et le poulain.'),
    q('Comment s’appelle le petit de la brebis ?', 'agneau', 'l’agneau', ['le chevreau', 'le veau', 'le lapereau'], 'Dans la famille du mouton : le bélier, la brebis et l’agneau.'),
    q('Comment s’appelle le petit de la truie ?', 'porcelet', 'le porcelet', ['le marcassin', 'l’agneau', 'le lapereau'], 'Le petit de la truie est le porcelet. Le marcassin, lui, est le petit du sanglier.'),
    q('Comment s’appelle le petit de la chèvre ?', 'chevreau', 'le chevreau', ['l’agneau', 'le faon', 'le veau'], 'Dans la famille de la chèvre : le bouc, la chèvre et le chevreau.'),
    q('Comment s’appelle le petit de la lapine ?', 'lapereau', 'le lapereau', ['le levraut', 'le souriceau', 'le chevreau'], 'Le petit de la lapine est le lapereau. Le levraut, lui, est le petit du lièvre.'),
    q('Comment s’appelle le petit de la cane ?', 'caneton', 'le caneton', ['le poussin', 'l’oison', 'le pigeonneau'], 'Le petit de la cane est le caneton. L’oison, lui, est le petit de l’oie.'),
    q('Comment s’appelle la femelle du cochon ?', 'cochon', 'la truie', ['la laie', 'la brebis', 'la jument'], 'La femelle du cochon est la truie. Le mâle est le verrat.'),
    q('Comment s’appelle la femelle du cheval ?', 'cheval', 'la jument', ['l’ânesse', 'la brebis', 'la truie'], 'La femelle du cheval est la jument. Le mâle est l’étalon.'),
    q('Comment s’appelle la femelle du mouton ?', 'mouton', 'la brebis', ['la chèvre', 'la biche', 'la truie'], 'La femelle du mouton est la brebis. Le mâle est le bélier.'),
    q('Comment s’appelle le mâle de la poule ?', 'poule', 'le coq', ['le jars', 'le canard', 'le bouc'], 'Le mâle de la poule est le coq. Le jars, lui, est le mâle de l’oie.'),
    q('Comment s’appelle le mâle de la vache ?', 'vache', 'le taureau', ['le bélier', 'le bouc', 'l’étalon'], 'Le mâle de la vache est le taureau.'),
    q('Comment s’appelle le mâle de la chèvre ?', 'chevre', 'le bouc', ['le bélier', 'le taureau', 'le verrat'], 'Le mâle de la chèvre est le bouc. Le bélier, lui, est le mâle de la brebis.')
  ];
  FAMILLES.forEach(function (m) { m.n = 4; m.sansNom = true; });

  var L_PAIN = { labour: 'Labourer le champ', semis: 'Semer les grains de blé', blevert: 'Le blé pousse', moisson: 'Moissonner le blé mûr', moulin: 'Moudre les grains en farine',
    petrin: 'Pétrir la pâte : farine, eau, sel, levure', pate: 'Laisser gonfler la pâte', four: 'Cuire au four' };
  var PAIN = [
    ordre('Au champ : remets le travail dans l’ordre.', ['labour', 'semis', 'blevert', 'moisson'], 'On prépare la terre, on sème les grains, on laisse pousser le blé, puis on le moissonne quand il est mûr.', { legendes: L_PAIN, aide: 'On ne peut semer que dans une terre préparée, et couper que du blé déjà mûr.' }),
    ouBien(q('En France, en quelle saison moissonne-t-on le blé ?', 'moisson', 'en été', ['au printemps', 'en automne', 'en hiver'], 'Le blé est mûr et doré en été : la moisson a lieu surtout en juillet.', { aide: 'Pour mûrir et sécher, le blé a besoin de longues journées chaudes et ensoleillées.', n: 4, sansNom: true }),
      q('Quelle machine coupe le blé mûr et sépare les grains de la paille ?', 'moisson', 'la moissonneuse-batteuse', ['la charrue', 'le semoir', 'le moulin'], 'La moissonneuse-batteuse coupe le blé, garde les grains et laisse la paille sur le champ.', { aide: 'La charrue retourne la terre, le semoir sème, le moulin écrase. Cherche le nom qui parle de moisson.', n: 4, sansNom: true })),
    ordre('Du grain au pain : remets les étapes dans l’ordre.', ['moulin', 'petrin', 'pate', 'four'], 'Le meunier moud les grains en farine. Le boulanger pétrit la pâte, la laisse gonfler, puis la cuit au four.', { legendes: L_PAIN, aide: 'Pour pétrir, il faut déjà de la farine. Et la pâte gonfle avant de cuire.' }),
    ouBien(q('Avant la cuisson, quel ingrédient fait gonfler la pâte à pain ?', 'pate', 'la levure', ['le sel', 'l’huile', 'le sucre'], 'La levure est faite de champignons minuscules. Ils fabriquent des bulles de gaz qui font gonfler la pâte.', { aide: 'C’est un ingrédient vivant : il fabrique de petites bulles de gaz dans la pâte.', n: 4, sansNom: true }),
      q('Avec quoi le meunier fabrique-t-il la farine ?', 'moulin', 'des grains de blé', ['de la paille', 'des feuilles de blé', 'du pain sec'], 'Le meunier écrase les grains de blé entre des meules ou des rouleaux : ils deviennent une poudre, la farine.', { aide: 'La farine se trouve à l’intérieur de la partie de la plante que l’on sème.', n: 4, sansNom: true })),
    ordre('Toute l’histoire du pain, du champ à la boulangerie.', ['semis', 'blevert', 'moisson', 'moulin', 'petrin', 'four'], 'On sème, le blé pousse, on le moissonne, on le moud en farine, on pétrit la pâte et on la cuit.', { legendes: L_PAIN, aide: 'D’abord le travail au champ, ensuite le moulin, et enfin la boulangerie.' })
  ];
  var L_LAIT = { traite: 'Traire la vache', creme: 'Récupérer la crème du lait', baratte: 'Battre la crème longtemps', beurre: 'Le beurre s’est formé',
    caille: 'Faire cailler le lait : il devient solide', moule: 'Égoutter le caillé dans un moule', sel: 'Saler le fromage', cave: 'L’affiner en cave pendant des semaines' };
  var LAITERIE = [
    ordre('Du lait au beurre : remets les étapes dans l’ordre.', ['traite', 'creme', 'baratte', 'beurre'], 'La crème est la partie grasse du lait. Quand on la bat longtemps, le gras se rassemble : c’est le beurre.', { legendes: L_LAIT, aide: 'Le beurre se fait avec la crème, et la crème se trouve dans le lait.' }),
    ouBien(q('Avec quoi fabrique-t-on le yaourt ?', 'lait', 'du lait et des ferments', ['du lait et de la farine', 'de la crème et du sel', 'du beurre et de l’eau'], 'Les ferments sont des bactéries utiles : gardées au chaud, elles transforment le lait en yaourt.', { aide: 'Dans un yaourt nature, il n’y a ni farine ni sel. Ce sont de minuscules êtres vivants qui épaississent le lait.', n: 4, sansNom: true }),
      q('Qu’est-ce que la crème ?', 'creme', 'la partie grasse du lait', ['du lait mélangé à de la farine', 'du lait très sucré', 'du fromage fondu'], 'La crème est la partie grasse du lait. Plus légère, elle remonte à la surface quand le lait repose.', { aide: 'On n’ajoute rien pour avoir de la crème : elle est déjà dans le lait de la vache.', n: 4, sansNom: true })),
    ordre('Du lait au fromage : remets les étapes dans l’ordre.', ['traite', 'caille', 'moule', 'sel', 'cave'], 'On fait cailler le lait, on égoutte le caillé dans un moule, on le sale, puis le fromage vieillit en cave : c’est l’affinage.', { legendes: L_LAIT, aide: 'Le lait doit d’abord devenir solide. On l’égoutte ensuite, et le fromage vieillit en dernier.' }),
    q('Quels animaux de la ferme donnent le lait de nos fromages ?', 'fromage', 'la vache, la chèvre et la brebis', ['la vache, la poule et la truie', 'seulement la vache', 'la vache, la jument et la cane'], 'On fait du fromage avec le lait de la vache, de la chèvre et de la brebis.', { aide: 'Seules les mères des mammifères ont du lait : pas la poule, ni la cane. Et le roquefort ne vient pas de la vache.', n: 4, sansNom: true }),
    ouBien(q('Pour donner du lait, une vache doit d’abord…', 'vache', 'avoir eu un veau', ['avoir mangé du fromage', 'avoir été tondue', 'avoir pondu un œuf'], 'Comme tous les mammifères, la vache fabrique du lait pour nourrir son petit.', { aide: 'À quoi sert le lait d’une maman ? À nourrir quelqu’un.', n: 4, sansNom: true }),
      q('Pourquoi laisse-t-on vieillir certains fromages en cave ?', 'cave', 'pour qu’ils prennent du goût', ['pour les faire fondre', 'pour les sucrer', 'pour les faire grossir'], 'En cave, le fromage change peu à peu de goût et de texture : c’est l’affinage. Il peut durer plusieurs mois.', { aide: 'La cave est fraîche : rien n’y fond, et on n’ajoute pas de sucre. Pense à la différence entre un fromage frais et un vieux fromage.', n: 4, sansNom: true }))
  ];
  var RECOLTES = [
    tri('asperge', 'printemps', 'L’asperge se récolte au printemps, d’avril à juin.'), tri('petitspois', 'printemps', 'Les petits pois se cueillent au printemps, en mai et en juin.'),
    tri('fraise', 'printemps', 'Les fraises de pleine terre mûrissent au printemps, surtout en mai et en juin.'),
    tri('tomate', 'ete', 'La tomate a besoin de chaleur : elle mûrit en été.'), tri('melon', 'ete', 'Le melon mûrit au soleil de l’été.'),
    tri('ble', 'ete', 'Le blé est moissonné en été, surtout en juillet.'), tri('peche', 'ete', 'Les pêches se cueillent en été.'),
    tri('raisin', 'automne', 'Les vendanges ont lieu surtout en septembre et en octobre, autour du début de l’automne.'), tri('citrouille', 'automne', 'Les citrouilles se récoltent en automne.'),
    tri('chataigne', 'automne', 'Les châtaignes tombent des arbres en automne.'), tri('pomme', 'automne', 'La plupart des pommes se cueillent en automne.'),
    tri('poireau', 'hiver', 'Le poireau résiste au froid : on en récolte encore en plein hiver.'), tri('chou', 'hiver', 'Certains choux supportent le gel : on en récolte encore en plein hiver.'),
    tri('endive', 'hiver', 'L’endive pousse à l’abri de la lumière et se récolte en hiver.')
  ];
  RECOLTES.forEach(function (m) { m.texte = m.bon === 'hiver' ? 'Quand presque tout le potager se repose, on récolte encore ' + m.mot + '. En quelle saison ?' : 'En France, en quelle saison récolte-t-on surtout ' + m.mot + ' ?'; });

  var F_CHAINE = { fleche: 'est mangé par', aide: 'Commence par la plante. Ensuite, cherche qui la mange, puis qui mange cet animal.' };
  var CHAINES = [
    q('Dans une chaîne alimentaire, que veut dire « herbe → lapin » ?', 'lapin', 'L’herbe est mangée par le lapin.', ['L’herbe mange le lapin.', 'Le lapin se transforme en herbe.'], 'La flèche se lit « est mangé par » : elle va de celui qui est mangé vers celui qui le mange.', { aide: 'Une plante n’a pas de bouche pour mordre. La flèche part de ce qui est mangé.', sansNom: true }),
    ordre('Construis la chaîne : qui est mangé par qui ?', ['herbe', 'lapin', 'renard'], 'Le lapin mange l’herbe, et le renard mange le lapin.', F_CHAINE),
    ordre('Construis la chaîne : qui est mangé par qui ?', ['ble', 'mulot', 'chouette'], 'Le mulot grignote les grains de blé. La chouette chasse le mulot, surtout la nuit.', F_CHAINE),
    ordre('Construis la chaîne : qui est mangé par qui ?', ['salade', 'limace', 'herisson'], 'La limace mange la salade, et le hérisson mange la limace : c’est l’ami du jardinier.', F_CHAINE),
    ouBien(q('Par quoi commence presque toujours une chaîne alimentaire ?', 'herbe', 'par une plante', ['par un gros animal', 'par un chasseur', 'par un insecte'], 'Les plantes fabriquent leur nourriture avec la lumière du soleil. Presque tous les animaux dépendent d’elles.', { aide: 'Un animal doit toujours manger quelqu’un ou quelque chose. Qui se nourrit sans manger personne ?', n: 4, sansNom: true }),
      q('Comment appelle-t-on un animal qui en chasse d’autres pour les manger ?', 'renard', 'un prédateur', ['une proie', 'un herbivore', 'un ruminant'], 'Le renard est un prédateur : il chasse d’autres animaux. L’animal qu’il chasse est sa proie.', { aide: 'La proie est celle qui est chassée. L’herbivore et le ruminant, eux, mangent des plantes.', n: 4, sansNom: true })),
    ordre('Une chaîne plus longue : qui est mangé par qui ?', ['herbe', 'sauterelle', 'poule', 'renard'], 'La sauterelle mange l’herbe, la poule gobe la sauterelle, et le renard attrape la poule.', F_CHAINE),
    ouBien(q('Si les chouettes disparaissent de la ferme, que risque-t-il de se passer ?', 'chouette', 'Les mulots deviennent nombreux et mangent plus de blé.', ['Les mulots disparaissent aussi.', 'Le blé pousse mieux.'], 'Sans la chouette pour les chasser, les mulots peuvent se multiplier. Chaque maillon de la chaîne compte.', { aide: 'La chouette mange des mulots, et les mulots mangent du blé. Que font les mulots si personne ne les chasse ?', sansNom: true }),
      q('Si les hérissons disparaissent du jardin, que risque-t-il de se passer ?', 'herisson', 'Les limaces deviennent nombreuses et mangent plus de salades.', ['Les limaces disparaissent aussi.', 'Les salades poussent mieux.'], 'Sans le hérisson pour les manger, les limaces peuvent se multiplier. Chaque maillon de la chaîne compte.', { aide: 'Le hérisson mange des limaces, et les limaces mangent des salades. Que font les limaces si personne ne les mange ?', sansNom: true }))
  ];

  /* le tableau de récolte : des nombres tirés au sort, une seule bonne réponse à chaque fois */
  var JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi'];
  var PRODUITS = [['pomme', 'pommes'], ['carotte', 'carottes'], ['tomate', 'tomates'], ['poire', 'poires'], ['salade', 'salades'], ['citrouille', 'citrouilles'], ['fraise', 'fraises']];
  function unique(l, pire) { var m = pire ? Math.min.apply(null, l) : Math.max.apply(null, l); return l.filter(function (x) { return x === m; }).length === 1 ? l.indexOf(m) : -1; }
  function somme(l) { return l.reduce(function (a, b) { return a + b; }, 0); }
  function nouvelleTable() {
    var ps = tire(PRODUITS, 4), v, ok;
    do {
      v = ps.map(function () { return JOURS.map(function () { return 2 + au(11); }); });
      ok = v.every(function (l) { return unique(l) >= 0 && unique(l, 1) >= 0; }) && JOURS.every(function (_, j) { return unique(v.map(function (l) { return l[j]; })) >= 0; });
    } while (!ok);
    return { produits: ps.map(function (p) { return { id: p[0], nom: p[1] }; }), jours: JOURS, v: v };
  }
  function nombres(bon, candidats) {
    var faux = [];
    candidats.concat([bon + 1, bon - 1, bon + 2, bon - 2, bon + 3]).forEach(function (x) { if (x > 0 && x !== bon && faux.indexOf(x) < 0 && faux.length < 3) faux.push(x); });
    return faux.map(String);
  }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  var TABLEAU = {
    lecture: function () {
      var t = nouvelleTable(), i = au(4), j = au(4), p = t.produits[i].nom, bon = t.v[i][j];
      return q('Combien de cagettes de ' + p + ' a-t-on récoltées ' + JOURS[j] + ' ?', { tableau: t, l: i, c: j, croix: true }, String(bon), nombres(bon, t.v[i].concat(t.v.map(function (l) { return l[j]; }))),
        'Suis la ligne « ' + maj(p) + ' » jusqu’à la colonne « ' + JOURS[j] + ' » : on lit ' + bon + '.', { aide: 'Trouve la ligne « ' + maj(p) + ' », puis la colonne « ' + JOURS[j] + ' ». La réponse est là où elles se croisent.', n: 4, mots: true, croissant: true });
    },
    jour: function () {
      var t = nouvelleTable(), i = au(4), p = t.produits[i].nom, k = unique(t.v[i]);
      return q('Quel jour a-t-on récolté le plus de ' + p + ' ?', { tableau: t, l: i, c: -1 }, JOURS[k], JOURS.filter(function (x, n) { return n !== k; }),
        'Sur la ligne « ' + maj(p) + ' », le plus grand nombre est ' + t.v[i][k] + ' : c’est ' + JOURS[k] + '.', { aide: 'Lis toute la ligne « ' + maj(p) + ' » et cherche le plus grand nombre. Puis remonte pour lire le jour.', n: 4, mots: true, fixe: JOURS });
    },
    produit: function () {
      var t = nouvelleTable(), j = au(4), col = t.v.map(function (l) { return l[j]; }), k = unique(col), noms = t.produits.map(function (p) { return 'les ' + p.nom; });
      return q(maj(JOURS[j]) + ', de quoi a-t-on récolté le plus de cagettes ?', { tableau: t, l: -1, c: j }, noms[k], noms.filter(function (x, n) { return n !== k; }),
        'Dans la colonne « ' + JOURS[j] + ' », le plus grand nombre est ' + col[k] + ' : ce sont ' + noms[k] + '.', { aide: 'Descends dans la colonne « ' + JOURS[j] + ' » et cherche le plus grand nombre. Puis lis le nom au début de la ligne.', n: 4, mots: true, fixe: noms });
    },
    total: function () {
      var t = nouvelleTable(), i = au(4), p = t.produits[i].nom, bon = somme(t.v[i]);
      return q('Combien de cagettes de ' + p + ' a-t-on récoltées en tout, du lundi au jeudi ?', { tableau: t, l: i, c: -1 }, String(bon), nombres(bon, [bon + 10, bon - 10]),
        'On additionne toute la ligne « ' + maj(p) + ' » : ' + t.v[i].join(' + ') + ' = ' + bon + '.', { aide: '« En tout » : on additionne les quatre nombres de la ligne « ' + maj(p) + ' ».', n: 4, mots: true, croissant: true });
    },
    ecart: function () {
      var t, j, a, b;
      do { t = nouvelleTable(); j = au(4); a = au(4); b = au(4); } while (t.v[a][j] <= t.v[b][j]);
      var bon = t.v[a][j] - t.v[b][j];
      return q(maj(JOURS[j]) + ', combien de cagettes de ' + t.produits[a].nom + ' a-t-on récoltées de plus que de ' + t.produits[b].nom + ' ?', { tableau: t, l: -1, c: j, deux: [a, b] }, String(bon),
        nombres(bon, [t.v[a][j] + t.v[b][j], t.v[a][j], t.v[b][j]]), 'On compare dans la colonne « ' + JOURS[j] + ' » : ' + t.v[a][j] + ' − ' + t.v[b][j] + ' = ' + bon + (bon > 1 ? ' cagettes' : ' cagette') + ' de plus.', { aide: '« De plus que » : on cherche la différence. Trouve les deux nombres dans la colonne « ' + JOURS[j] + ' », puis fais une soustraction.', n: 4, mots: true, croissant: true });
    },
    barres: function () {
      var t = nouvelleTable(), i = au(4), j = au(4), p = t.produits[i], bon = t.v[i][j];
      return q('D’après le diagramme, combien de cagettes de ' + p.nom + ' a-t-on récoltées ' + JOURS[j] + ' ?', { barres: { titre: 'Cagettes de ' + p.nom, id: p.id, noms: JOURS, v: t.v[i], c: j } }, String(bon), nombres(bon, []),
        'La barre de ' + JOURS[j] + ' monte jusqu’au nombre ' + bon + '.', { aide: 'Trouve la barre de ' + JOURS[j] + ', suis son sommet vers la gauche et lis le nombre. Entre deux nombres écrits, il y en a un autre.', n: 4, mots: true, croissant: true });
    },
    creux: function () {
      var t = nouvelleTable(), i = au(4), p = t.produits[i], k = unique(t.v[i], 1);
      return q('D’après le diagramme, quel jour la récolte de ' + p.nom + ' a-t-elle été la plus petite ?', { barres: { titre: 'Cagettes de ' + p.nom, id: p.id, noms: JOURS, v: t.v[i], c: k } }, JOURS[k], JOURS.filter(function (x, n) { return n !== k; }),
        'La barre la plus courte est celle de ' + JOURS[k] + ' : ' + t.v[i][k] + ' cagettes.', { aide: 'La plus petite récolte a la barre la plus basse. Lis le jour écrit dessous.', n: 4, mots: true, fixe: JOURS });
    }
  };

  var Q_ANNEE = 'En quelle saison fait-on surtout ce travail à la ferme ?';
  function tache(id, bon, mot, fait) { return tri(id, bon, fait, mot, Q_ANNEE); }
  var ANNEE = [
    tache('laine', 'printemps', 'Tondre les moutons', 'On tond les moutons au printemps : ils n’auront pas trop chaud en été, et leur laine aura repoussé pour l’hiver.'),
    tache('graine', 'printemps', 'Semer les carottes et les salades au potager', 'Au printemps, la terre se réchauffe : c’est le moment de semer au potager.'),
    tache('vache', 'printemps', 'Ramener les vaches au pré, où l’herbe a repoussé', 'Au printemps, l’herbe repousse : les vaches quittent l’étable pour le pré.'),
    tache('moisson', 'ete', 'Moissonner le blé mûr', 'Le blé est mûr en été : c’est la moisson.'),
    tache('paille', 'ete', 'Mettre la paille en bottes après la moisson', 'Après la moisson, en été, les tiges de blé séchées sont mises en bottes : c’est la paille.'),
    tache('tomate', 'ete', 'Arroser le potager et cueillir les tomates', 'En été, il fait chaud et sec : on arrose, et les tomates mûrissent.'),
    tache('raisin', 'automne', 'Vendanger le raisin', 'Le raisin est mûr surtout en septembre et en octobre : ce sont les vendanges.'),
    tache('semis', 'automne', 'Semer le blé d’hiver, qui passera la saison froide en terre', 'Le blé d’hiver est semé en automne. Il passe l’hiver en terre et sera moissonné l’été suivant.'),
    tache('citrouille', 'automne', 'Ramasser les pommes et les citrouilles', 'Les pommes et les citrouilles se récoltent en automne.'),
    tache('etable', 'hiver', 'Nourrir les vaches à l’étable avec le foin', 'En hiver, l’herbe ne pousse presque plus : les vaches restent à l’étable et mangent le foin récolté à la belle saison.'),
    tache('arbre_hiver', 'hiver', 'Tailler les pommiers qui n’ont plus de feuilles', 'On taille les pommiers en hiver, quand ils sont au repos, sans feuilles.'),
    tache('outils', 'hiver', 'Réparer les outils en attendant les beaux jours', 'En hiver, il y a moins de travail dans les champs : on en profite pour réparer les outils.')
  ];

  var ORIGINES = [
    q('Les pâtes sont le plus souvent fabriquées avec…', null, 'ble', ['pdt', 'mais', 'betterave'], 'Les pâtes sont faites de semoule de blé dur et d’eau.'),
    q('Quel légume coupe-t-on pour faire des frites ?', null, 'pdt', ['carotte', 'betterave', 'mais'], 'Les frites sont des pommes de terre coupées en bâtonnets, puis cuites dans l’huile par un adulte.'),
    q('En France, le sucre vient surtout de…', null, 'betterave', ['ble', 'pdt', 'carotte'], 'En France, le sucre vient surtout de la betterave sucrière. Dans les pays chauds, on utilise la canne à sucre.'),
    q('De quelle plante presse-t-on les graines pour faire de l’huile ?', null, 'tournesol', ['pdt', 'betterave', 'carotte'], 'On presse les graines de tournesol pour en tirer de l’huile.'),
    q('Quelle plante donne les grains du pop-corn ?', null, 'mais', ['ble', 'petitspois', 'tournesol'], 'Le pop-corn, ce sont des grains de maïs qui éclatent à la chaleur.'),
    q('Le ketchup est fait surtout avec…', null, 'tomate', ['fraise', 'cerise', 'betterave'], 'Le ketchup est une sauce de tomates cuites, avec du vinaigre et du sucre.'),
    q('Quelle plante donne le plus souvent la farine du pain ?', null, 'ble', ['tournesol', 'petitspois', 'betterave'], 'La farine du pain est le plus souvent une poudre de grains de blé moulus.'),
    q('Quel animal donne la laine des pulls ?', null, 'mouton', ['vache', 'cochon', 'cheval'], 'La laine est le poil du mouton, tondu puis filé.'),
    q('De quel animal vient le jambon ?', null, 'cochon', ['vache', 'mouton', 'cheval'], 'Le jambon est de la viande de cochon.'),
    q('Sans quoi ne peut-on pas faire une omelette ?', null, 'oeuf', ['lait', 'fromage', 'farine'], 'Une omelette, ce sont des œufs battus puis cuits à la poêle.'),
    q('Avec quoi fait-on le plus souvent de la compote ?', null, 'pomme', ['carotte', 'poireau', 'pdt'], 'La compote, ce sont des fruits cuits, le plus souvent des pommes.'),
    q('Le beurre est fabriqué avec…', null, 'lait', ['oeuf', 'miel', 'farine'], 'Le beurre est fabriqué avec la crème du lait.')
  ];
  ['les pâtes', 'les frites', 'le sucre', 'l’huile', 'le pop-corn', 'le ketchup', 'la farine', 'la laine', 'le jambon', 'l’omelette', 'la compote', 'le beurre'].forEach(function (mot, i) { ORIGINES[i].sujet = { mot: mot }; ORIGINES[i].n = 4; });

  var DEFI = [
    q('Combien de temps la poule couve-t-elle ses œufs avant la naissance des poussins ?', 'poussin', '21 jours', ['3 jours', '3 mois'], 'La poule couve ses œufs pendant environ 21 jours, soit trois semaines.', { aide: 'C’est plus long que quelques jours, mais bien plus court qu’une saison entière.' }),
    q('Une poule peut-elle pondre des œufs sans coq ?', 'oeuf', 'Oui, mais ces œufs ne donneront jamais de poussin.', ['Non, jamais.', 'Oui, et ils donneront des poussins.'], 'La poule pond même sans coq. Mais il faut un coq pour qu’un poussin se forme dans l’œuf.', { aide: 'Dans beaucoup de poulaillers, il n’y a que des poules, et elles pondent. Mais un poussin a une mère et un père.' }),
    q('La vache est un ruminant. Qu’est-ce que cela veut dire ?', 'vache', 'Elle fait remonter l’herbe dans sa bouche pour la mâcher une deuxième fois.', ['Elle dort debout.', 'Elle ne mange que la nuit.'], 'La vache rumine : elle remâche l’herbe avalée. Son estomac a quatre poches pour bien la digérer.', { aide: 'Une vache couchée dans le pré bouge souvent la mâchoire, même sans brouter. Que fait-elle ?' }),
    q('Pourquoi les abeilles sont-elles précieuses pour le verger ?', 'abeille', 'Elles portent le pollen de fleur en fleur : les fleurs deviennent des fruits.', ['Elles arrosent les arbres.', 'Elles mangent les fruits abîmés.'], 'En butinant, les abeilles transportent le pollen d’une fleur à l’autre : c’est la pollinisation, qui permet à beaucoup de fruits de se former.', { aide: 'L’abeille se couvre de poudre jaune, le pollen, puis va sur une autre fleur.' }),
    q('À quoi sert le fumier, la paille salie par les animaux ?', 'paille', 'À nourrir la terre des champs.', ['À nourrir les vaches.', 'À fabriquer la farine.'], 'Le fumier est un engrais naturel : étalé sur les champs, il nourrit la terre.', { aide: 'Les vaches ne mangent pas la paille salie. Mais en pourrissant, elle devient un engrais.' }),
    q('Quelle est la différence entre le foin et la paille ?', 'foin', 'Le foin est de l’herbe séchée qui se mange ; la paille, des tiges de blé pour la litière.', ['C’est exactement la même chose.', 'Le foin vient du blé et la paille vient de l’herbe.'], 'Le foin est de l’herbe séchée, que les animaux mangent en hiver. La paille, ce sont les tiges du blé : elle sert surtout de litière.', { aide: 'L’un se mange, l’autre sert à faire un lit bien sec. Dans la moisson, que reste-t-il une fois les grains enlevés ?' }),
    q('Combien d’œufs une poule pond-elle ?', 'poule', 'Au plus un par jour.', ['Une dizaine par jour.', 'Un seul par mois.'], 'Une poule pond au plus un œuf par jour, et pas tous les jours.', { aide: 'Fabriquer un œuf prend environ une journée entière à la poule.' }),
    q('Quelle partie de la carotte mange-t-on ?', 'carotte', 'la racine', ['la tige', 'les feuilles', 'le fruit'], 'La carotte que l’on mange est une grosse racine.', { aide: 'Les feuilles de la carotte sont en l’air. La partie orange, elle, grandit sous la terre.' }),
    q('Combien de pattes a une abeille ?', 'abeille', 'six', ['quatre', 'huit'], 'L’abeille est un insecte : comme tous les insectes, elle a six pattes.', { aide: 'L’abeille est un insecte. Quatre pattes, c’est la vache ; huit, c’est l’araignée.' }),
    q('Lequel de ces animaux est omnivore, c’est-à-dire qu’il mange de tout ?', { mot: 'omnivore' }, 'cochon', ['vache', 'mouton', 'cheval'], 'Le cochon est omnivore : il mange des plantes et de petits animaux. La vache, le mouton et le cheval sont herbivores.', { n: 4 })
  ];
  DEFI.forEach(function (m) { if (typeof m.sujet === 'string') m.sansNom = true; });

  var M7 = [
    { id: 'familles', titre: 'Les familles de la ferme', icone: 'agneau', saison: 'printemps', but: 6, bilan: 'Tu connais le nom des mâles, des femelles et des petits de la ferme.', manches: function () { return FAMILLES; } },
    { id: 'origines', titre: 'D’où ça vient ?', icone: 'tournesol', saison: 'printemps', but: 8, bilan: 'Derrière chaque aliment, tu sais retrouver la plante ou l’animal de la ferme.', manches: function () { return ORIGINES; } },
    { id: 'pain', titre: 'Du grain au pain', icone: 'pain', saison: 'ete', but: 5, ordonne: true, bilan: 'Semer, moissonner, moudre, pétrir, cuire : tu connais toute l’histoire du pain.', manches: function () { return PAIN; } },
    { id: 'laiterie', titre: 'Du lait au fromage', icone: 'fromage', saison: 'ete', but: 5, ordonne: true, bilan: 'Beurre, yaourt, fromage : tu sais comment on transforme le lait.', manches: function () { return LAITERIE; } },
    { id: 'recoltes', titre: 'Le calendrier des récoltes', icone: 'citrouille', saison: 'automne', but: 9, bacs: BACS_SAISONS, bilan: 'Tu sais en quelle saison se récoltent les fruits et les légumes.', manches: function () { return RECOLTES; } },
    { id: 'chaines', titre: 'Qui mange qui ?', icone: 'renard', saison: 'automne', but: 6, ordonne: true, bilan: 'Tu sais construire une chaîne alimentaire, de la plante au prédateur.', manches: function () { return CHAINES; } },
    { id: 'tableau', titre: 'Le tableau de récolte', icone: 'pomme', saison: 'automne', but: 6, ordonne: true, bilan: 'Tu sais lire un tableau et un diagramme en barres.',
      manches: function () { return ['lecture', 'jour', 'produit', 'barres', 'total', 'ecart', 'creux'].map(function (k) { return { gen: TABLEAU[k], sorte: k }; }); } },
    { id: 'annee', titre: 'L’année à la ferme', icone: 'outils', saison: 'hiver', but: 8, bacs: BACS_SAISONS, bilan: 'Du printemps à l’hiver, tu connais le travail de la ferme.', manches: function () { return ANNEE; } },
    { id: 'defi', titre: 'Le grand défi', icone: 'etoile', saison: 'hiver', but: 7, bilan: 'Bravo : tu connais vraiment bien la ferme !', manches: function () { return DEFI; } }
  ];

  /* ═════════════ LES AIDES ═════════════ */
  // À la première erreur, on parle de la carte touchée, sans jamais nommer la bonne réponse. À la deuxième, « fait » explique tout.
  var QUI = {
    'le veau': 'Le veau est le petit de la vache.', 'le poulain': 'Le poulain est le petit de la jument.', 'l’agneau': 'L’agneau est le petit de la brebis.', 'le chevreau': 'Le chevreau est le petit de la chèvre.',
    'le porcelet': 'Le porcelet est le petit de la truie.', 'le lapereau': 'Le lapereau est le petit de la lapine.', 'le marcassin': 'Le marcassin est le petit de la laie : il vit dans la forêt.', 'le faon': 'Le faon est le petit de la biche ou de la chevrette.',
    'le levraut': 'Le levraut est le petit du lièvre.', 'le souriceau': 'Le souriceau est le petit de la souris.', 'le poussin': 'Le poussin est le petit de la poule.', 'l’oison': 'L’oison est le petit de l’oie.', 'le pigeonneau': 'Le pigeonneau est le petit du pigeon.',
    'la laie': 'La laie est la femelle du sanglier.', 'la brebis': 'La brebis est la mère de l’agneau.', 'la jument': 'La jument est la mère du poulain.', 'l’ânesse': 'L’ânesse est la femelle de l’âne.', 'la truie': 'La truie est la mère du porcelet.',
    'la chèvre': 'La chèvre est la mère du chevreau.', 'la biche': 'La biche est la femelle du cerf.', 'le jars': 'Le jars est le mâle de l’oie.', 'le canard': 'Le canard est le mâle de la cane.', 'le bouc': 'Le bouc est le père du chevreau.',
    'le bélier': 'Le bélier est le père de l’agneau.', 'l’étalon': 'L’étalon est le père du poulain.', 'le taureau': 'Le taureau est le père du veau.', 'le verrat': 'Le verrat est le père du porcelet.'
  };
  var CLIMAT = { printemps: 'Au printemps, la terre se réchauffe et l’herbe repousse.', ete: 'En été, il fait chaud et les journées sont longues.', automne: 'En automne, les feuilles changent de couleur et tombent.', hiver: 'En hiver, il fait froid et beaucoup d’arbres n’ont plus de feuilles.' };
  var MURIT = { printemps: 'Au printemps, la terre se réchauffe : on récolte seulement ce qui pousse tôt.', ete: 'En été, on récolte les plantes qui ont besoin de beaucoup de chaleur.',
    automne: 'En automne, on récolte ce qui a mûri lentement, jusqu’aux premiers jours frais.', hiver: 'En hiver, il gèle : on récolte seulement ce qui supporte le froid.' };
  var PISTES = {
    repas: { os: 'L’os, c’est pour ronger, avec de bonnes dents.', biberon: 'Le biberon de lait, c’est pour un bébé.', miel: 'Le miel, les abeilles le gardent pour elles.', foin: 'Le foin est de l’herbe séchée, pour les animaux qui broutent.', fleur: 'La fleur donne du nectar, sucré, aux insectes.', grains: 'Les graines se picorent avec un bec.' },
    donne: { poule: 'La poule a des plumes. Elle pond.', vache: 'La vache nourrit son veau. Elle a des mamelles.', abeille: 'L’abeille est un insecte. Elle va de fleur en fleur.', canard: 'Le canard a des plumes. Il nage.', mouton: 'Le mouton a un manteau tout bouclé.', cochon: 'Le cochon a la peau rose, avec très peu de poils.', cheval: 'Le cheval porte les cavaliers.',
      lait: 'Le lait vient d’une maman qui nourrit son bébé avec ses mamelles.', oeuf: 'Un œuf, ça se pond.', laine: 'La laine est le poil d’un animal tout bouclé.', miel: 'Le miel est fabriqué par des insectes.' },
    maisons: { ruche: 'La ruche est pleine de petits insectes qui volent.', niche: 'La niche est une petite maison pour un animal qui aboie.', mare: 'La mare, c’est de l’eau : on y nage.', poulailler: 'Le poulailler abrite des oiseaux qui pondent.', etable: 'L’étable est un grand bâtiment pour de gros animaux.',
      vache: 'La vache est très grosse. Elle a besoin de beaucoup de place.', poule: 'La poule dort perchée, à l’abri du renard.', abeille: 'L’abeille vit avec des milliers de sœurs.', chien: 'Le chien garde la maison.', canard: 'Le canard a des pattes palmées pour nager.' },
    panier: { fruits: 'Ici, ce sont les fruits : souvent sucrés, on les mange au goûter ou au dessert.', legumes: 'Ici, ce sont les légumes du potager : on les mange en salade, en soupe ou avec le plat.', animaux: 'Ici, on met ce qui vient de la vache, de la poule ou des abeilles.' },
    origines: { pdt: 'C’est un légume qui grossit sous la terre. On en fait de la purée.', mais: 'Avec le maïs, on fait de la polenta.', betterave: 'De la betterave sucrière, on tire du sucre.', carotte: 'La carotte se croque crue, râpée ou cuite.', ble: 'Avec le blé, on fait de la semoule et de la farine.', petitspois: 'Les petits pois sont des graines vertes, rangées dans une gousse.',
      tournesol: 'Les graines de tournesol donnent de l’huile.', fraise: 'Avec les fraises, on fait de la confiture.', cerise: 'La cerise a un noyau. On en fait du clafoutis.', vache: 'La vache donne du lait et de la viande de bœuf.', cochon: 'Le cochon a des poils raides, les soies : on ne les tricote pas.', mouton: 'Le mouton donne de la laine.', cheval: 'Le cheval porte des cavaliers. Son poil est court.',
      lait: 'Le lait sert à faire du yaourt et du fromage.', fromage: 'Le fromage est fait avec du lait.', farine: 'La farine sert à faire du pain et des gâteaux.', poireau: 'Le poireau finit plutôt en soupe.', oeuf: 'L’œuf est pondu par la poule.', miel: 'Le miel est fabriqué par les abeilles.' },
    defi: { vache: 'La vache ne mange que des plantes : elle est herbivore.', mouton: 'Le mouton ne mange que des plantes : il est herbivore.', cheval: 'Le cheval ne mange que des plantes : il est herbivore.' }
  };
  // mission, manche, carte touchée → la première aide
  function piste(id, t, v) {
    if (t.aide) return t.aide;
    if (id === 'trouve') return 'Ça, c’est ' + NOMS[v] + '. ' + PORTRAIT[t.bon];
    if (id === 'bebes') return PETITS[v][2] + ' Cherche le grand animal qui ressemble au bébé.';
    if (id === 'familles') return QUI[v];
    if (id === 'saisons') return CLIMAT[v] + ' Regarde bien l’image.';
    if (id === 'recoltes') return MURIT[v];
    if (id === 'annee') return CLIMAT[v] + ' Est-ce le bon moment pour ce travail ?';
    return PISTES[id] && PISTES[id][v];
  }

  var Missions = { piste: piste, 4: M4, 7: M7, NOMS: NOMS, SAISONS: SAISONS, JOURS: JOURS, TABLEAU: TABLEAU, melange: melange, tire: tire, unique: unique, somme: somme, nouvelleTable: nouvelleTable };
  if (typeof module !== 'undefined' && module.exports) module.exports = Missions; else racine.Missions = Missions;
})(typeof window !== 'undefined' ? window : this);
