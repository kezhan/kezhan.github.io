/* Les gardiens de la planète : les six étapes (l'étoile, puis 1 à 5), et les missions que l'on fait avec le doigt (gestes.js).
 * Une mission garde pour toujours sa série (4, 7 ou 9) et son id : c'est ainsi que la partie est enregistrée. On en ajoute, on n'en renomme pas.
 * Les étapes ★ et 1 puisent dans la série 4, les étapes 2 et 3 dans la 7, les étapes 4 et 5 dans la 9.
 * E.regles : les règles des nouvelles missions ; le jeu et verifier.js les demandent ici. */
(function () {
  'use strict';
  var M = window.MISSIONS, R = {};

  /* ====================== L'étoile ====================== */
  M[4].push(
    { id: 'fleurs', titre: 'Les fleurs ont soif', icone: 'arrosoir', retiens: 'Une plante a besoin d’eau. Sans eau, elle se penche, puis elle sèche.', etapes: [{
      type: 'arroser', fleurs: 4, consigne: 'Promène l’arrosoir au-dessus des fleurs.', bravo: 'Les fleurs se redressent : elles ont bu !' }] },
    { id: 'abris', titre: 'Chacun sa maison', icone: 'nid', retiens: 'Chaque animal a besoin d’un endroit pour se cacher et se reposer. On ne casse pas sa maison.', etapes: [{
      type: 'poser', decor: 'pre', consigne: 'Glisse chaque animal dans sa maison.', bravo: 'Tout le monde est rentré à la maison !',
      places: [{ id: 'nid', d: 'nid', nom: 'le nid' }, { id: 'feuilles', d: 'tasFeuilles', nom: 'le tas de feuilles' }, { id: 'eau', d: 'petiteMare', nom: 'la mare' }, { id: 'ruche', d: 'ruche', nom: 'la ruche' }],
      objets: [
        { d: 'oiseau', nom: 'L’oiseau', va: 'nid', dire: 'C’est l’oiseau. Il a des plumes, et il pond ses œufs dans un nid.' },
        { d: 'herisson', nom: 'Le hérisson', va: 'feuilles', dire: 'C’est le hérisson. Il dort tout l’hiver, bien caché sous les feuilles.' },
        { d: 'poisson', nom: 'Le poisson', va: 'eau', dire: 'C’est le poisson. Il vit et respire dans l’eau.' },
        { d: 'abeille', nom: 'L’abeille', va: 'ruche', dire: 'C’est l’abeille. Elle fait du miel avec ses sœurs dans la ruche.' }
      ] }] },
    /* ====================== Étape 1 ====================== */
    { id: 'papillons', titre: 'Le carnet des papillons', icone: 'papillonJaune', retiens: 'Pour savoir si la nature va bien, on compte les animaux, et on recommence chaque année.', etapes: [{
      type: 'compter', consigne: 'Compte les papillons de chaque couleur. Fais monter chaque colonne jusqu’au bon nombre.', bravo: 'Ton carnet est juste ! Tu comptes comme les scientifiques.',
      sortes: [{ d: 'papillonJaune', nom: 'jaunes', c: '#f2b91f' }, { d: 'papillonBleu', nom: 'bleus', c: '#3f8fd4' }, { d: 'papillonRouge', nom: 'rouges', c: '#e2574c' }], max: 6 }] },
    { id: 'reparer', titre: 'L’atelier de réparation', icone: 'tournevis', retiens: 'Un objet cassé n’est pas toujours un déchet : souvent, on peut le réparer.', etapes: [{
      type: 'poser', decor: 'atelier', consigne: 'Ne jette rien ! Glisse le bon outil sur chaque objet à réparer.', bravo: 'Tout est réparé : rien à jeter !',
      places: [{ id: 'doudou', d: 'doudouCasse', apres: 'doudou', nom: 'le doudou déchiré' }, { id: 'velo', d: 'veloPlat', apres: 'velo', nom: 'le vélo au pneu à plat' }, { id: 'livre', d: 'livreCasse', apres: 'livre', nom: 'le livre à la page déchirée' }, { id: 'camion', d: 'camionCasse', apres: 'camion', nom: 'le camion à la roue dévissée' }],
      objets: [
        { d: 'aiguille', nom: 'L’aiguille et le fil', va: 'doudou', dire: 'C’est l’aiguille et le fil. Ils servent à coudre le tissu.' },
        { d: 'pompe', nom: 'La pompe', va: 'velo', dire: 'C’est la pompe. Elle remet de l’air dans un pneu.' },
        { d: 'adhesif', nom: 'Le ruban adhésif', va: 'livre', dire: 'C’est le ruban adhésif. Il colle deux morceaux de papier.' },
        { d: 'tournevis', nom: 'Le tournevis', va: 'camion', dire: 'C’est le tournevis. Il serre les vis.' }
      ] }] }
  );

  /* ====================== Étapes 2 et 3 ====================== */
  M[7].push(
    { id: 'compost', titre: 'Le bon compost', icone: 'terreau',
      savoir: 'Dans le compost, des milliards d’êtres minuscules, des champignons et des vers mangent les restes. Ils ont besoin d’air et d’eau, comme nous. Il faut plusieurs mois pour obtenir de la terre.',
      etapes: [{ type: 'compost', couches: 6, consigne: 'Remplis le bac à compost : une couche brune et sèche, puis une couche verte et humide, et ainsi de suite.',
        melanger: 'Maintenant, il faut de l’air ! Fais tourner la fourche dans le bac.',
        fond: 'Commence par du brun : au fond, les branches et les feuilles sèches laissent passer l’air.',
        tropVert: 'Deux couches vertes de suite, c’est trop mouillé : ça s’écrase et ça sent mauvais. Ajoute du brun.',
        tropBrun: 'Deux couches brunes de suite, c’est trop sec : plus rien ne se transforme. Ajoute du vert.',
        bravo: 'Quelques mois plus tard, les vers et les êtres minuscules ont tout transformé en bonne terre brune.' }] },
    { id: 'hotel', titre: 'L’hôtel des petites bêtes', icone: 'coccinelle',
      savoir: 'Un tas de bois, des tiges creuses ou des feuilles laissées dans un coin du jardin suffisent souvent : c’est déjà un hôtel, et il est gratuit.',
      etapes: [{ type: 'poser', decor: 'pre', lire: true, consigne: 'Touche une petite bête pour savoir ce qu’elle cherche, puis glisse-la dans la bonne chambre.', bravo: 'L’hôtel est complet ! Ces petites bêtes aident le jardin : elles portent le pollen, mangent des pucerons ou font de la terre.',
        places: [{ id: 'tiges', d: 'chambreTiges', nom: 'Tiges creuses' }, { id: 'feuilles', d: 'chambreFeuilles', nom: 'Feuilles sèches' }, { id: 'bois', d: 'chambreBois', nom: 'Vieux bois humide' }, { id: 'paille', d: 'chambrePaille', nom: 'Pot rempli de paille' }],
        objets: [
          { d: 'osmie', nom: 'Abeille sauvage', va: 'tiges', dire: 'Cette abeille vit seule. Elle pond ses œufs à la file, dans un tuyau étroit.' },
          { d: 'coccinelle', nom: 'Coccinelle', va: 'feuilles', dire: 'La coccinelle passe l’hiver au sec, serrée contre ses amies, sous ce qui est tombé des arbres.' },
          { d: 'cloporte', nom: 'Cloporte', va: 'bois', dire: 'Le cloporte est un cousin du crabe : il lui faut de l’humidité. Il grignote les troncs morts.' },
          { d: 'perceOreille', nom: 'Perce-oreille', va: 'paille', dire: 'Le perce-oreille sort la nuit. Le jour, il se cache dans un endroit sombre, plein de brins secs.' }
        ] }] },
    { id: 'filtre', titre: 'Le filtre à eau', icone: 'eau',
      savoir: 'Ton filtre retient ce qui se voit. Les microbes, bien plus petits, passent à travers : dans une vraie usine, on les élimine ensuite. L’eau de ton filtre est claire, mais elle ne se boit pas.',
      etapes: [{ type: 'filtrer', consigne: 'Empile trois couches dans la bouteille renversée, puis verse l’eau sale. Combien de saletés arrivent dans le verre ?',
        couches: [{ id: 'gravier', d: 'gravier', nom: 'Graviers' }, { id: 'sable', d: 'sable', nom: 'Sable' }, { id: 'coton', d: 'coton', nom: 'Coton' }],
        vide: 'Il faut trois couches : glisse les graviers, le sable et le coton dans la bouteille.',
        sable: 'Le sable n’a pas de coton juste en dessous pour le retenir : il coule avec l’eau dans le verre !',
        bouche: 'Les feuilles et les cailloux arrivent en premier sur une couche trop fine : elle se bouche. Que faut-il mettre tout en haut ?',
        bravo: 'L’eau est claire ! Les graviers arrêtent les grosses saletés, le sable les petites, et le coton retient le sable.' }] }
  );

  /* ====================== Étapes 4 et 5 ====================== */
  M[9].push(
    { id: 'panneau', titre: 'Face au Soleil', icone: 'soleil',
      savoir: 'Un panneau penché reçoit la même lumière étalée sur une plus grande surface : chaque morceau en reçoit moins. Certaines centrales font tourner leurs panneaux toute la journée pour suivre le Soleil.',
      etapes: [
        { type: 'panneau', soleils: [-55], consigne: 'Le matin, le Soleil est bas. Tourne le panneau pour qu’il reçoive le plus de lumière possible.', bravo: 'Oui ! Les rayons arrivent bien droit sur le panneau : c’est là qu’il produit le plus.', aide: 'Regarde les rayons : ils doivent arriver tout droit sur le panneau, comme une équerre.' },
        { type: 'panneau', soleils: [30], consigne: 'L’après-midi, le Soleil a changé de place. Tourne encore le panneau.', bravo: 'Oui ! Le Soleil se déplace dans le ciel : il faut suivre.', aide: 'Regarde les rayons : ils doivent arriver tout droit sur le panneau, comme une équerre.' },
        { type: 'panneau', soleils: [-60, 0, 15], fixe: true, consigne: 'Sur un toit, le panneau ne tourne pas. Trouve la position qui donne le plus d’énergie en tout, sur les trois moments de la journée.', bravo: 'Bien trouvé ! Ce n’est parfait à aucun moment, mais c’est le meilleur total de la journée.', aide: 'Ne suis pas un seul Soleil : cherche une position entre les trois, et compare les totaux.' }
      ] },
    { id: 'reserve', titre: 'Garder le courant', icone: 'eclair',
      savoir: 'Ces nombres sont des ordres de grandeur. Garder de l’électricité en fait toujours perdre un peu : le plus simple est souvent de s’en servir quand elle est produite, par exemple en lançant le lave-linge à midi.',
      etapes: [
        { type: 'reserve', quoi: 'lac', rend: [3, 4], besoins: [3, 6, 9], consigne: 'À midi, le Soleil donne trop de courant. Ce lac, rempli par une pompe, en rend 3 blocs sur 4. Mets-y juste ce qu’il faut pour le soir : {b} blocs.' },
        { type: 'reserve', quoi: 'batterie', rend: [9, 10], besoins: [9], consigne: 'Cette batterie rend 9 blocs sur 10. Le soir, la ville a besoin de {b} blocs. Combien faut-il en garder ?' },
        { type: 'reserve', quoi: 'hydrogene', rend: [1, 3], besoins: [2, 3, 4], consigne: 'Avec du courant, on fabrique de l’hydrogène, un gaz qui se garde des mois. Mais il ne rend qu’1 bloc sur 3. Il faut {b} blocs le soir.' }
      ] }
  );

  /* ====================== Les six étapes ======================
   * l : [mission, ce qu'elle change dans la ville…]. Chaque étape fait reverdir toute la ville : les huit morceaux y sont, une fois chacun. */
  M.ETAPES = [
    { serie: '4', l: [['fleurs', 'facades', 'parc'], ['maison1', 'energie', 'transport'], ['plage1', 'riviere'], ['abris', 'vie'], ['arbres1', 'arbres'], ['tri1', 'rues']] },
    { serie: '4', l: [['tri2', 'rues', 'transport'], ['papillons', 'vie'], ['maison2', 'energie'], ['plage2', 'riviere'], ['reparer', 'facades'], ['jardin', 'arbres', 'parc']] },
    { serie: '7', l: [['tri', 'rues'], ['compost', 'parc'], ['recycle', 'facades', 'energie'], ['hotel', 'vie', 'arbres'], ['trajets', 'transport'], ['eau', 'riviere']] },
    { serie: '7', l: [['mare', 'vie', 'parc'], ['filtre', 'riviere'], ['temps', 'rues'], ['sources', 'energie', 'transport'], ['mix', 'arbres', 'facades']] },
    { serie: '9', l: [['litres', 'riviere', 'vie'], ['panneau', 'arbres', 'parc'], ['kwh', 'energie'], ['co2', 'transport', 'rues'], ['budget', 'facades']] },
    { serie: '9', l: [['semaine', 'rues'], ['reserve', 'energie', 'transport'], ['frigos', 'parc', 'facades'], ['terrain', 'arbres'], ['enquete', 'vie', 'riviere']] }
  ];
  M.ETAPES.forEach(function (e) { e.missions = e.l.map(function (x) { var m = M[e.serie].filter(function (y) { return y.id === x[0]; })[0]; m.villes = x.slice(1); return m; }); });

  /* ====================== Les règles ====================== */
  // les couches du compost, de bas en haut : ce qui ne va pas si l'on ajoute celle-ci ('' : tout va bien)
  R.compost = function (pile, neuve) { return !pile.length ? neuve === 'vert' ? 'fond' : '' : pile[pile.length - 1] === neuve ? neuve === 'vert' ? 'tropVert' : 'tropBrun' : ''; };
  // les couches du filtre, de haut en bas
  R.filtre = function (l) { return l.length < 3 || l.indexOf(null) >= 0 ? 'vide' : l.indexOf('coton') !== l.indexOf('sable') + 1 ? 'sable' : l[0] !== 'gravier' ? 'bouche' : ''; };
  // ce que reçoit un panneau, sur 100 ; les angles sont en degrés depuis la verticale, le Soleil et la face du panneau
  R.recu = function (soleil, face) { return 100 * Math.max(0, Math.cos((soleil - face) * Math.PI / 180)); };
  R.total = function (soleils, face) { return soleils.reduce(function (t, s) { return t + R.recu(s, face); }, 0); };
  R.meilleur = function (soleils) { var m = 0, t = -1, a, x; for (a = -80; a <= 80; a++) { x = R.total(soleils, a); if (x > t) { t = x; m = a; } } return { angle: m, total: t }; };
  R.panneau = function (soleils, face) { return R.total(soleils, face) >= 0.985 * R.meilleur(soleils).total; };
  // combien de blocs garder pour en retrouver b
  R.reserve = function (rend, b) { return b * rend[1] / rend[0]; };
  M.regles = R;
})();
