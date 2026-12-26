// La maison des grands : tout ce que le jeu sait, en données. Huit activités à 4 ans, dix à 7 ans.
// Sortes de manches : depose (glisser des pièces dans des zones : bacs, cases à ordonner, table, plan, colonnes, personnage, sac),
// relier (paires ou deux colonnes), dose (verser juste ce qu'il faut), geste (déplacer le lacet ou le tissu, étape par étape),
// reglage (les boutons de la machine), phrase (remettre les mots dans l'ordre), choix (une question, des réponses).
// Une manche est un objet, ou une fonction (hasard) qui en fabrique un : M.concret la rend prête à jouer.
// verifier.js (node) relit tout ce fichier et contrôle que chaque défi a une solution juste.
(function () {
  'use strict';
  var M = { MISSIONS: { 4: [], 7: [] } };

  /* ───────── hasard reproductible ───────── */
  M.alea = function (graine) { var a = graine >>> 0; return function () { a = (a + 0x6D2B79F5) >>> 0; var t = a; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; };
  M.melange = function (t, rnd) { var r = t.slice(), i, j, x; for (i = r.length - 1; i > 0; i--) { j = Math.floor(rnd() * (i + 1)); x = r[i]; r[i] = r[j]; r[j] = x; } return r; };
  function tire(t, n, rnd) { return M.melange(t, rnd).slice(0, n); }
  function un(t, rnd) { return t[Math.floor(rnd() * t.length)]; }

  /* ───────── petites fabriques ───────── */
  // une pièce : id (et dessin du même nom), mot, zone où elle va (rien : un piège, qui reste dehors), et le reste
  function pc(id, mot, z, plus) { var p = { id: id, img: id, mot: mot }, k; if (z) p.z = z; for (k in (plus || {})) p[k] = plus[k]; return p; }
  function zn(id, mot, plus) { var z = { id: id, img: id, mot: mot }, k; for (k in (plus || {})) z[k] = plus[k]; return z; }

  /* ═════════════════════════ 4 ANS ═════════════════════════ */

  /* ───────── 1. je m'habille ───────── */
  var HABITS = {
    slip: pc('slip', 'Le slip', 'noe'),
    tshirt: pc('tshirt', 'Le T-shirt', 'noe'),
    pantalon: pc('pantalon', 'Le pantalon', 'noe', { apres: ['slip'], avant: 'D’abord le slip, ensuite le pantalon.' }),
    short: pc('short', 'Le short', 'noe', { apres: ['slip'], avant: 'D’abord le slip, ensuite le short.' }),
    chaussettes: pc('chaussettes', 'Les chaussettes', 'noe'),
    chaussures: pc('chaussures', 'Les chaussures', 'noe', { apres: ['chaussettes', 'pantalon'], avant: 'Les chaussures, c’est à la fin : d’abord le pantalon et les chaussettes.' }),
    pull: pc('pull', 'Le pull', 'noe'),
    manteau: pc('manteau', 'Le manteau', 'noe', { apres: ['pull'], avant: 'D’abord le pull, et le manteau par-dessus.' }),
    impermeable: pc('impermeable', 'L’imperméable', 'noe'),
    bottes: pc('bottes', 'Les bottes', 'noe'),
    bonnet: pc('bonnet', 'Le bonnet', 'noe'),
    echarpe: pc('echarpe', 'L’écharpe', 'noe'),
    gants: pc('gants', 'Les gants', 'noe', { apres: ['manteau'], avant: 'Les gants en dernier : avec des gants, on n’arrive plus à fermer son manteau.' }),
    sandales: pc('sandales', 'Les sandales', 'noe'),
    chapeau: pc('chapeau', 'Le chapeau de soleil', 'noe'),
    lunettesSoleil: pc('lunettesSoleil', 'Les lunettes de soleil', 'noe')
  };
  function habille(txt, meteo, motMeteo, base, bons, pieges, savoir) {
    return function (rnd) {
      var pieces = bons.map(function (id) { return Object.assign({}, HABITS[id]); }).concat(pieges.map(function (q) { var p = Object.assign({}, HABITS[q[0]]); delete p.z; delete p.apres; p.aide = q[1]; return p; }));
      return { t: 'depose', forme: 'perso', direct: true, txt: txt, savoir: savoir, meteo: { img: meteo, mot: motMeteo }, base: base, zones: [{ id: 'noe', mot: 'Noé' }], pieces: M.melange(pieces, rnd) };
    };
  }
  M.MISSIONS[4].push({ id: 'habille', nom: 'Je m’habille', ico: 'tshirt', teinte: '#ffe1d6',
    retenir: 'on s’habille dans l’ordre, et on regarde le temps qu’il fait avant de choisir.',
    defi: 'Demain matin, choisis tes habits en regardant par la fenêtre, et habille-toi tout seul.',
    manches: [
      habille('C’est le matin. Habille Noé dans le bon ordre : glisse les habits sur lui.', 'soleil', 'Il fait bon', {}, ['slip', 'tshirt', 'pantalon', 'chaussettes', 'chaussures'], [], 'Le slip d’abord, les chaussures à la fin. Noé est prêt !'),
      habille('Il pleut ! Que met Noé pour sortir sans être mouillé ?', 'pluie', 'Il pleut', { slip: 1, tshirt: 1, pantalon: 1, chaussettes: 1 }, ['impermeable', 'bottes'],
        [['sandales', 'Des sandales sous la pluie ? Les pieds seraient tout mouillés.'], ['chapeau', 'Le chapeau de soleil, c’est quand il fait beau.'], ['lunettesSoleil', 'Pas de soleil aujourd’hui : pas besoin de lunettes de soleil.']],
        'L’imperméable et les bottes : Noé peut sauter dans les flaques !'),
      habille('Il neige, il fait très froid. Habille Noé bien chaudement.', 'neige', 'Il neige', { slip: 1, tshirt: 1, pantalon: 1, chaussettes: 1 }, ['pull', 'manteau', 'bottes', 'bonnet', 'echarpe', 'gants'],
        [['sandales', 'Des sandales dans la neige ? Brr, les pieds gelés !'], ['chapeau', 'Le chapeau de soleil ne tient pas chaud. Cherche le bonnet.']],
        'Pull, manteau, bonnet, écharpe, gants et bottes : même pas froid !'),
      habille('Grand soleil, il fait très chaud. Que met Noé ?', 'soleil', 'Il fait chaud', { slip: 1 }, ['tshirt', 'short', 'sandales', 'chapeau'],
        [['bonnet', 'Un bonnet quand il fait chaud ? Noé aurait trop chaud.'], ['manteau', 'Le manteau, c’est pour l’hiver.'], ['echarpe', 'L’écharpe, c’est quand il fait froid.']],
        'Des habits légers et un chapeau pour protéger la tête du soleil.')
    ] });

  /* ───────── 2. je mets la table ───────── */
  // un couvert : des emplacements dans un set de table, en pourcentage du set
  var PLACES = {
    complet: { assiette: [28, 26, 44, 60], fourchette: [3, 22, 23, 70], couteau: [74, 40, 23, 58], verre: [73, 2, 25, 36] },
    duo: { assiette: [8, 20, 54, 72], verre: [66, 6, 30, 46] },
    seul: { assiette: [20, 12, 60, 80] }
  };
  var NOMS_COUVERT = { assiette: 'L’assiette', fourchette: 'La fourchette', couteau: 'Le couteau', verre: 'Le verre' };
  var AIDE_COUVERT = { assiette: 'L’assiette va au milieu.', fourchette: 'La fourchette va à gauche de l’assiette.', couteau: 'Le couteau va à droite de l’assiette.', verre: 'Le verre va en haut, au-dessus du couteau.' };
  function table(txt, sorte, convives, enTrop, savoir) {
    return function (rnd) {
      var zones = [], pieces = [], genres = Object.keys(PLACES[sorte]);
      convives.forEach(function (qui, i) {
        genres.forEach(function (g) {
          var r = PLACES[sorte][g];
          zones.push({ id: 's' + i + '-' + g, g: g, set: i, cap: 1, mot: NOMS_COUVERT[g] + ' de ' + M.NOMS[qui], x: r[0], y: r[1], w: r[2], h: r[3] });
          pieces.push({ id: g + i, img: g, mot: NOMS_COUVERT[g], g: g, aide: AIDE_COUVERT[g] });
        });
      });
      (enTrop || []).forEach(function (g, i) { pieces.push({ id: g + 'x' + i, img: g, mot: NOMS_COUVERT[g], g: g, aide: AIDE_COUVERT[g] }); });
      return { t: 'depose', forme: 'table', direct: true, fin: 'zones', txt: txt, savoir: savoir, convives: convives, sorte: sorte, zones: zones, pieces: M.melange(pieces, rnd) };
    };
  }
  M.NOMS = { noe: 'Noé', mila: 'Mila', papa: 'Papa', maman: 'Maman', mamie: 'Mamie', chat: 'Praline' };
  M.MISSIONS[4].push({ id: 'table', nom: 'Je mets la table', ico: 'diner', teinte: '#ffe9b8',
    retenir: 'une assiette par personne ; la fourchette à gauche, le couteau à droite, le verre en haut.',
    defi: 'Ce soir, compte combien vous êtes à table, et mets une assiette et un verre pour chacun.',
    manches: [
      table('Mets le couvert de Noé : glisse chaque chose à sa place.', 'complet', ['noe'], [], 'L’assiette au milieu, la fourchette à gauche, le couteau à droite, le verre en haut.'),
      table('Ils sont trois à table. Donne une assiette à chacun.', 'seul', ['noe', 'mila', 'maman'], ['assiette'], 'Trois personnes, trois assiettes. Il en reste une : on la range dans le placard.'),
      table('Toute la famille mange ensemble : une assiette et un verre pour chacun.', 'duo', ['papa', 'maman', 'mila', 'noe'], [], 'Quatre personnes : quatre assiettes et quatre verres. Bien compté !'),
      table('Mamie vient dîner avec Noé. Mets deux couverts complets.', 'complet', ['mamie', 'noe'], [], 'Deux couverts bien mis. À table !')
    ] });

  /* ───────── 3. je range ma chambre ───────── */
  var BOITES = { caisse: zn('caisse', 'La caisse à jouets'), bibli: zn('bibli', 'L’étagère à livres'), panier: zn('panier', 'Le panier à linge'), pot: zn('pot', 'Le pot à crayons'), lit: zn('lit', 'Le lit') };
  var AIDE_BOITE = { caisse: 'C’est un jouet : il va dans la caisse à jouets.', bibli: 'C’est un livre : il va sur l’étagère.', panier: 'C’est un habit : il va dans le panier à linge.', pot: 'Ça sert à dessiner : dans le pot à crayons.', lit: 'Ça, c’est pour dormir : sur le lit.' };
  function range(txt, boites, objets, savoir) {
    return function (rnd) {
      return { t: 'depose', forme: 'bacs', direct: true, txt: txt, savoir: savoir, zones: boites.map(function (b) { return BOITES[b]; }),
        pieces: M.melange(objets.map(function (o) { return pc(o[0], o[1], o[2], { aide: AIDE_BOITE[o[2]] }); }), rnd) };
    };
  }
  M.MISSIONS[4].push({ id: 'chambre', nom: 'Je range ma chambre', ico: 'caisse', teinte: '#d9f0ff',
    retenir: 'chaque chose a sa place : quand on range, on retrouve tout.',
    defi: 'Avant le dîner, range cinq choses de ta chambre à leur place. Compte-les !',
    manches: [
      range('Quel bazar ! Range chaque objet dans sa boîte.', ['caisse', 'bibli'], [['cubes', 'Les cubes', 'caisse'], ['voiture', 'La voiture', 'caisse'], ['livre', 'Le livre', 'bibli'], ['livreBleu', 'Le livre bleu', 'bibli']], 'Les jouets dans la caisse, les livres sur l’étagère.'),
      range('Les jouets, les livres, et les habits sales : chacun sa place.', ['caisse', 'bibli', 'panier'], [['ballon', 'Le ballon', 'caisse'], ['dino', 'Le dinosaure', 'caisse'], ['livreVert', 'Le livre vert', 'bibli'], ['livre', 'Le livre', 'bibli'], ['tshirt', 'Le T-shirt', 'panier'], ['chaussettes', 'Les chaussettes', 'panier']], 'Les habits sales vont dans le panier à linge, pas par terre !'),
      range('Encore plus d’objets ! Où vont les crayons ?', ['caisse', 'bibli', 'panier', 'pot'], [['puzzle', 'Le puzzle', 'caisse'], ['poupee', 'La poupée', 'caisse'], ['livreBleu', 'Le livre bleu', 'bibli'], ['pantalon', 'Le pantalon', 'panier'], ['pull', 'Le pull', 'panier'], ['crayon', 'Le crayon', 'pot'], ['feutre', 'Le feutre', 'pot']], 'Les crayons dans leur pot : ils ne se perdent plus.'),
      range('C’est bientôt l’heure de dormir. Range tout, et prépare le lit.', ['caisse', 'pot', 'panier', 'lit'], [['voiture', 'La voiture', 'caisse'], ['cubes', 'Les cubes', 'caisse'], ['crayons', 'Les crayons', 'pot'], ['feutre', 'Le feutre', 'pot'], ['chaussettes', 'Les chaussettes', 'panier'], ['tshirtBleu', 'Le T-shirt', 'panier'], ['doudou', 'Le doudou', 'lit'], ['pyjama', 'Le pyjama', 'lit']], 'Une chambre bien rangée, le doudou et le pyjama sur le lit. Bonne nuit !')
    ] });

  /* ───────── 4. ma journée ───────── */
  var MOMENTS = { reveil: 'Je me réveille', petitDej: 'Je prends mon petit-déjeuner', brosseDents: 'Je me brosse les dents', partir: 'Je pars', diner: 'Je mange', bain: 'Je prends mon bain',
    pyjama: 'Je mets mon pyjama', histoire: 'J’écoute une histoire', dodo: 'Je dors', chaussettes: 'Je mets mes chaussettes', chaussures: 'Je mets mes chaussures', manteau: 'Je mets mon manteau',
    mains: 'Je me lave les mains', deshabille: 'Je me déshabille', seche: 'Je me sèche' };
  // une suite à remettre en ordre : des cases numérotées ; à 4 ans chaque carte est vérifiée tout de suite, à 7 ans on valide à la fin
  function suite(txt, cartes, savoir, direct, plus) {
    return function (rnd) {
      var pieces = cartes.map(function (c, i) { return { id: c[0], img: c[0], mot: c[1], z: 'c' + (i + 1) }; }), m = M.melange(pieces, rnd), k = 0;
      while (m.every(function (p, i) { return p === pieces[i]; }) && k++ < 9) m = M.melange(pieces, rnd);
      var d = { t: 'depose', forme: 'cases', direct: direct, txt: txt, savoir: savoir, zones: cartes.map(function (c, i) { return { id: 'c' + (i + 1), mot: 'Case ' + (i + 1), num: i + 1, cap: 1 }; }), pieces: m };
      if (!direct) d.regles = [{ r: 'tous', aide: 'Pose toutes les cartes dans les cases avant de valider.' }, { r: 'bon', aide: 'Presque ! Les cartes qui reviennent ne sont pas à la bonne place.' }];
      for (var c in (plus || {})) d[c] = plus[c];
      return d;
    };
  }
  function journee(txt, ids, savoir) { return suite(txt, ids.map(function (id) { return [id, MOMENTS[id]]; }), savoir, true); }
  M.MISSIONS[4].push({ id: 'journee', nom: 'Ma journée', ico: 'reveil', teinte: '#fff0b8',
    retenir: 'le matin et le soir, on fait toujours les choses dans le même ordre : c’est la routine.',
    defi: 'Ce soir, fais ta routine sans qu’on te la rappelle : pyjama, dents, histoire, dodo.',
    manches: [
      journee('C’est le matin. Remets les images dans l’ordre : que fait Noé d’abord ?', ['reveil', 'petitDej', 'brosseDents'], 'Je me réveille, je déjeune, puis je me brosse les dents.'),
      journee('C’est le soir. Remets la routine du coucher dans l’ordre.', ['bain', 'pyjama', 'histoire', 'dodo'], 'Le bain, le pyjama, une histoire, et au lit !'),
      journee('Noé va sortir. Il met son manteau juste avant d’ouvrir la porte. Remets les images dans l’ordre.', ['chaussettes', 'chaussures', 'manteau', 'partir'], 'Les chaussettes avant les chaussures, puis le manteau, et on ouvre la porte.'),
      journee('C’est l’heure du repas. Que fait-on avant, et après ?', ['mains', 'diner', 'brosseDents', 'dodo'], 'On se lave les mains avant de manger, et les dents après.'),
      journee('Et maintenant, le bain tout seul, du début à la fin.', ['deshabille', 'bain', 'seche', 'pyjama'], 'Je me déshabille, je me lave, je me sèche et je mets mon pyjama.')
    ] });

  /* ───────── 5. je trie le linge ───────── */
  function paires(txt, n, proches, savoir) {
    return function (rnd) {
      var coul = ['rouge', 'bleu', 'vert', 'jaune', 'violet'], mot = ['uni', 'raies', 'pois', 'etoile', 'coeur'], choix = [], k, i, c, m;
      if (proches) {          // des chaussettes qui se ressemblent : même couleur, autre motif, ou l'inverse
        c = tire(coul, 2, rnd); m = tire(mot, 3, rnd);
        choix = [[c[0], m[0]], [c[0], m[1]], [c[1], m[0]], [c[1], m[1]], [c[0], m[2]], [c[1], m[2]]].slice(0, n);
      } else { c = tire(coul, n, rnd); for (i = 0; i < n; i++) choix.push([c[i], mot[i % 2]]); }
      var items = [];
      choix.forEach(function (x, j) { k = 'ch-' + x[0] + '-' + x[1]; items.push({ id: k + '-a', img: k, mot: 'Une chaussette', k: j }, { id: k + '-b', img: k, mot: 'Une chaussette', k: j }); });
      return { t: 'relier', forme: 'paires', txt: txt, savoir: savoir, aide: 'Ces deux chaussettes ne sont pas pareilles. Regarde bien la couleur et le dessin.', items: M.melange(items, rnd) };
    };
  }
  M.MISSIONS[4].push({ id: 'linge', nom: 'Je trie le linge', ico: 'panierCouleurs', teinte: '#e3dcff',
    retenir: 'le blanc avec le blanc, les couleurs ensemble, et les chaussettes par deux.',
    defi: 'Quand le linge est sec, retrouve toutes les paires de chaussettes et roule-les ensemble.',
    manches: [
      function (rnd) {
        return { t: 'depose', forme: 'bacs', direct: true, txt: 'Avant la machine, on trie : le linge blanc d’un côté, les couleurs de l’autre.', savoir: 'Le blanc lavé avec du rouge devient tout rose : on les sépare.',
          zones: [zn('panierBlanc', 'Le blanc'), zn('panierCouleurs', 'Les couleurs')],
          pieces: M.melange([pc('tshirtBlanc', 'Le T-shirt blanc', 'panierBlanc'), pc('chaussetteBlanche', 'La chaussette blanche', 'panierBlanc'), pc('servietteBlanche', 'La serviette blanche', 'panierBlanc'),
            pc('tshirt', 'Le T-shirt rouge', 'panierCouleurs'), pc('pantalon', 'Le pantalon bleu', 'panierCouleurs'), pc('pull', 'Le pull vert', 'panierCouleurs')].map(function (p) { p.aide = p.z === 'panierBlanc' ? 'C’est blanc : dans le panier du blanc.' : 'C’est coloré : dans le panier des couleurs.'; return p; }), rnd) };
      },
      paires('Le linge est sec. Remets les chaussettes par deux : touche deux chaussettes pareilles.', 3, false, 'Trois belles paires !'),
      paires('Attention, celles-ci se ressemblent beaucoup. Regarde bien la couleur et le dessin.', 5, true, 'Même couleur et même dessin : c’est une paire.'),
      function (rnd) {
        return { t: 'depose', forme: 'bacs', direct: true, txt: 'À qui sont ces habits ? Les grands pour Papa, les petits pour Noé.', savoir: 'Les grands habits pour Papa, les petits pour Noé. Chacun sa pile !',
          zones: [{ id: 'papa', tete: 'papa', mot: 'Papa' }, { id: 'noe', tete: 'noe', mot: 'Noé' }],
          pieces: M.melange([pc('grandPull', 'Le grand pull', 'papa'), pc('grandPantalon', 'Le grand pantalon', 'papa'), pc('grandeChaussette', 'La grande chaussette', 'papa'),
            pc('petitPull', 'Le petit pull', 'noe'), pc('petitPantalon', 'Le petit pantalon', 'noe'), pc('petiteChaussette', 'La petite chaussette', 'noe')].map(function (p) { p.aide = p.z === 'papa' ? 'C’est grand : c’est à Papa.' : 'C’est tout petit : c’est à Noé.'; return p; }), rnd) };
      }
    ] });

  /* ───────── 6. je fais mon sac ───────── */
  function sac(txt, image, motImage, bag, motSac, bons, pieges, savoir) {
    return function (rnd) {
      return { t: 'depose', forme: 'sac', direct: true, txt: txt, savoir: savoir, panneau: { p: 'image', img: image, mot: motImage }, zones: [zn(bag, motSac)],
        pieces: M.melange(bons.map(function (b) { return pc(b[0], b[1], bag); }).concat(pieges.map(function (b) { return pc(b[0], b[1], null, { aide: b[2] }); })), rnd) };
    };
  }
  M.MISSIONS[4].push({ id: 'sac', nom: 'Je fais mon sac', ico: 'sacDos', teinte: '#ffd9d2',
    retenir: 'avant de partir, on pense à ce dont on aura besoin là où on va.',
    defi: 'La prochaine fois que tu sors, prépare ton sac tout seul : la gourde, le goûter, et ton doudou si tu veux.',
    manches: [
      sac('Noé va à l’école. Que met-il dans son sac ?', 'portail', 'À l’école', 'sacDos', 'Le sac à dos', [['doudou', 'Le doudou'], ['gourde', 'La gourde'], ['gouter', 'La boîte à goûter'], ['chaussons', 'Les chaussons']],
        [['bouee', 'La bouée', 'La bouée, c’est pour la piscine.'], ['casserole', 'La casserole', 'La casserole reste à la cuisine !'], ['telecommande', 'La télécommande', 'La télécommande reste à côté de la télé.']], 'Le doudou, la gourde, le goûter et les chaussons : le sac d’école est prêt.'),
      sac('Aujourd’hui, piscine ! Que faut-il emporter ?', 'piscine', 'À la piscine', 'sacPiscine', 'Le sac de piscine', [['maillot', 'Le maillot de bain'], ['servietteBain', 'La serviette'], ['bonnetBain', 'Le bonnet de bain'], ['lunettesNat', 'Les lunettes de piscine']],
        [['echarpe', 'L’écharpe', 'Pas besoin d’écharpe pour nager.'], ['cubes', 'Les cubes', 'Les cubes n’aiment pas l’eau : ils restent à la maison.'], ['livre', 'Le livre', 'Le livre serait tout mouillé.']], 'Maillot, serviette, bonnet et lunettes : plouf !'),
      sac('Noé dort chez Mamie ce soir. Que met-il dans sa valise ?', 'nuit', 'Une nuit chez Mamie', 'valise', 'La valise', [['pyjama', 'Le pyjama'], ['brosseDents', 'La brosse à dents'], ['doudou', 'Le doudou'], ['tshirt', 'Un T-shirt propre']],
        [['casserole', 'La casserole', 'Mamie a déjà des casseroles !'], ['arrosoir', 'L’arrosoir', 'L’arrosoir reste près des plantes.'], ['bouee', 'La bouée', 'Pas de piscine chez Mamie cette nuit.']], 'Le pyjama, la brosse à dents, le doudou et des habits propres.'),
      sac('Grand soleil : on part en promenade. Que faut-il dans le sac ?', 'soleil', 'Il fait très chaud', 'sacDos', 'Le sac à dos', [['chapeau', 'Le chapeau'], ['cremeSolaire', 'La crème solaire'], ['gourde', 'La gourde'], ['lunettesSoleil', 'Les lunettes de soleil']],
        [['bonnet', 'Le bonnet', 'Un bonnet au soleil ? Trop chaud !'], ['gants', 'Les gants', 'Les gants, c’est pour l’hiver.'], ['parapluie', 'Le parapluie', 'Il ne pleut pas aujourd’hui.']], 'De l’eau, un chapeau et de la crème : on est protégé du soleil.')
    ] });

  /* ───────── 7. j'arrose et je nourris ───────── */
  var POTS = {
    plante: { img: 'plante', mot: 'La plante', unite: 'goutte', peu: 'La plante a encore soif.', trop: 'Trop d’eau ! La plante a les pieds qui baignent.' },
    grandePlante: { img: 'grandePlante', mot: 'La grande plante', unite: 'goutte', peu: 'La grande plante a encore soif.', trop: 'Trop d’eau, ça déborde !' },
    cactus: { img: 'cactus', mot: 'Le cactus', unite: 'goutte', peu: 'Même le cactus veut un peu d’eau.', trop: 'Le cactus boit très peu. Trop d’eau le rend malade.' },
    fleur: { img: 'fleur', mot: 'La fleur', unite: 'goutte', peu: 'La fleur a encore soif.', trop: 'Trop d’eau pour la fleur !' },
    gamelle: { img: 'gamelle', mot: 'La gamelle de Praline', unite: 'croquette', peu: 'Praline a encore faim.', trop: 'Trop de croquettes ! Praline aurait mal au ventre.' },
    bolEau: { img: 'bolEau', mot: 'Le bol d’eau de Praline', unite: 'goutte', peu: 'Praline veut encore un peu d’eau.', trop: 'Le bol déborde !' },
    bocalPoisson: { img: 'bocalPoisson', mot: 'Le poisson Bubulle', unite: 'paillette', peu: 'Bubulle n’a rien à manger.', trop: 'Trop de nourriture : l’eau devient sale.' }
  };
  M.UNITES = { goutte: ['goutte d’eau', 'gouttes d’eau'], croquette: ['cuillère de croquettes', 'cuillères de croquettes'], paillette: ['pincée de paillettes', 'pincées de paillettes'] };
  function dose(txt, liste, savoir) {
    return { t: 'dose', txt: txt, savoir: savoir, pots: liste.map(function (q) { var p = Object.assign({ id: q[0], besoin: q[1], max: q[2] }, POTS[q[0]]); return p; }) };
  }
  M.MISSIONS[4].push({ id: 'soin', nom: 'J’arrose et je nourris', ico: 'arrosoir', teinte: '#d8f3dc',
    retenir: 'les plantes et les animaux ont besoin de nous : ni trop, ni trop peu.',
    defi: 'Demande quelle plante tu peux arroser, ou donne à manger à ton animal avec un grand.',
    manches: [
      dose('La plante a soif. Donne-lui 2 gouttes d’eau : touche la plante, puis le bouton vert.', [['plante', 2, 4]], 'Deux gouttes, pas plus : la plante est contente.'),
      dose('Le cactus boit très peu, la grande plante boit beaucoup. Regarde les gouttes dessinées.', [['cactus', 1, 4], ['grandePlante', 3, 4]], 'Une goutte pour le cactus, trois pour la grande plante.'),
      dose('Praline a faim et soif. Donne-lui ses croquettes et son eau.', [['gamelle', 3, 5], ['bolEau', 2, 4]], 'Trois cuillères de croquettes et de l’eau fraîche. Miaou, merci !'),
      dose('Trois plantes à arroser. Chacune veut sa quantité : compte bien.', [['fleur', 2, 5], ['cactus', 1, 5], ['grandePlante', 4, 5]], 'Chaque plante a eu juste ce qu’il lui faut.'),
      dose('Tout le monde attend ! Le poisson mange une toute petite pincée.', [['bocalPoisson', 1, 4], ['gamelle', 3, 5], ['plante', 2, 4]], 'Ni trop, ni trop peu : tu prends bien soin de tout le monde.')
    ] });

  /* ───────── 8. les mots magiques ───────── */
  var MOTS = {
    bonjour: { id: 'bonjour', img: 'bonjour', mot: 'Bonjour', quand: '« Bonjour », c’est quand on arrive ou qu’on rencontre quelqu’un.' },
    stp: { id: 'stp', img: 'stp', mot: 'S’il te plaît', quand: '« S’il te plaît », c’est quand on demande quelque chose.' },
    merci: { id: 'merci', img: 'merci', mot: 'Merci', quand: '« Merci », c’est quand on reçoit quelque chose ou qu’on nous aide.' },
    pardon: { id: 'pardon', img: 'pardon', mot: 'Pardon', quand: '« Pardon », c’est quand on a fait mal ou une bêtise sans le vouloir.' },
    aurevoir: { id: 'aurevoir', img: 'aurevoir', mot: 'Au revoir', quand: '« Au revoir », c’est quand quelqu’un s’en va.' }
  };
  var SITUATIONS = {
    merci: [[['mamie', 'gateau', 'noe'], 'Mamie donne une part de gâteau à Noé. Que dit Noé ?'], [['papa', 'manteau', 'noe'], 'Papa aide Noé à mettre son manteau. Que dit Noé ?'], [['mila', 'cadeau', 'noe'], 'Mila offre un cadeau à Noé. Que dit Noé ?']],
    stp: [[['noe', 'verre', 'maman'], 'Noé voudrait un verre d’eau. Que dit-il à Maman ?'], [['noe', 'ballon', 'mila'], 'Noé aimerait jouer avec le ballon de Mila. Que lui dit-il ?'], [['noe', 'livre', 'papa'], 'Noé voudrait que Papa lui lise une histoire. Que dit-il ?']],
    bonjour: [[['noe', 'maison', 'mamie'], 'Noé arrive chez Mamie. Que dit-il en entrant ?'], [['noe', 'soleil', 'papa'], 'Le matin, Noé retrouve Papa dans la cuisine. Que dit-il ?']],
    pardon: [[['noe', 'tour', 'mila'], 'Oh ! Noé a fait tomber la tour de Mila sans le vouloir. Que dit-il ?'], [['noe', 'pied', 'papa'], 'Aïe ! Noé a marché sur le pied de Papa. Que dit-il ?']],
    aurevoir: [[['mamie', 'porte', 'noe'], 'Le soir, Mamie rentre chez elle. Que lui dit Noé ?'], [['noe', 'portail', 'maman'], 'Noé entre dans sa classe, Maman repart. Que dit Noé ?']]
  };
  function politesse(bon, avecAuRevoir) {
    return function (rnd) {
      var s = un(SITUATIONS[bon], rnd), ids = ['bonjour', 'stp', 'merci', 'pardon'].concat(avecAuRevoir ? ['aurevoir'] : []);
      return { t: 'choix', tuiles: true, annonce: true, txt: s[1], savoir: MOTS[bon].quand, panneau: { p: 'duo', duo: s[0] },
        options: ids.map(function (id) { var m = MOTS[id]; return id === bon ? { id: id, img: m.img, mot: m.mot, ok: true } : { id: id, img: m.img, mot: m.mot, aide: m.quand + ' Écoute encore, et cherche un autre mot.' }; }) };
    };
  }
  M.MISSIONS[4].push({ id: 'mots', nom: 'Les mots magiques', ico: 'merci', teinte: '#ffdbe6',
    retenir: 'bonjour, s’il te plaît, merci, pardon, au revoir : cinq petits mots qui font plaisir à tout le monde.',
    defi: 'Aujourd’hui, compte tes mots magiques sur tes doigts. Arriveras-tu à cinq ?',
    manches: [politesse('merci'), politesse('stp'), politesse('bonjour'), politesse('pardon'), politesse('aurevoir', true), function (rnd) { return politesse(un(['merci', 'stp', 'pardon'], rnd), true)(rnd); }] });

  /* ═════════════════════════ 7 ANS ═════════════════════════ */

  /* ───────── 1. je fais mes lacets ───────── */
  var NOEUD = [
    { txt: 'Croise les lacets : fais glisser le bout rouge par-dessus le lacet bleu.', de: [12, 28], vers: [98, 22], faux: [[60, 12]], aide: 'Le rouge doit passer de l’autre côté, par-dessus le bleu.' },
    { txt: 'Passe le bout rouge sous le pont, dans le trou entre les lacets.', de: [98, 22], vers: [60, 62], faux: [[24, 22]], aide: 'Vise le petit trou, juste sous le croisement.' },
    { txt: 'Tire sur les bouts vers l’extérieur pour bien serrer.', de: [92, 24], vers: [112, 46], faux: [[60, 30]], aide: 'Pour serrer, on tire vers l’extérieur.' },
    { txt: 'Fais une boucle avec le lacet bleu : ramène son bout près du nœud. C’est l’oreille du lapin.', de: [8, 46], vers: [50, 74], faux: [[14, 16]], aide: 'La boucle se ferme en revenant près du nœud.' },
    { txt: 'Fais tourner le lacet rouge autour de la boucle.', de: [112, 46], vers: [50, 46], faux: [[106, 84]], aide: 'Le rouge fait le tour de l’oreille du lapin, tout près du nœud.' },
    { txt: 'Pousse le rouge dans le petit trou : une deuxième boucle ! Tire-la vers la droite.', de: [84, 88], vers: [102, 40], faux: [[18, 88]], aide: 'La deuxième boucle sort de l’autre côté, à droite.' }
  ];
  function geste(objet, depart, etapes, pieges, txt, savoir) {
    return { t: 'geste', objet: objet, depart: depart, txt: txt, savoir: savoir, etapes: etapes.map(function (e) { var c = Object.assign({}, e); if (!pieges) c.faux = []; return c; }) };
  }
  M.MISSIONS[7].push({ id: 'lacets', nom: 'Je fais mes lacets', ico: 'lacets', teinte: '#d5f2ef',
    retenir: 'croiser, passer dessous, serrer ; une boucle, le tour, et on tire : le nœud est fait.',
    defi: 'Prends une vraie chaussure sur tes genoux et refais les six gestes. Dix essais, et ça vient tout seul !',
    manches: [
      geste('lacets', 0, NOEUD.slice(0, 3), false, 'D’abord le nœud simple. Fais glisser le bout du lacet jusqu’au rond.', 'Croiser, passer dessous, serrer : c’est le nœud simple.'),
      geste('lacets', 3, NOEUD.slice(3), false, 'Maintenant les boucles. Fais glisser le bout du lacet jusqu’au rond.', 'Une boucle, le tour, on passe dans le trou et on tire.'),
      suite('Remets les images du nœud dans l’ordre, puis valide.', [['g-lacets-1', 'Je croise'], ['g-lacets-3', 'Je serre'], ['g-lacets-4', 'Une boucle'], ['g-lacets-6', 'Le nœud est fait']], 'On croise, on serre, on fait une boucle, et voilà le nœud.', false),
      geste('lacets', 0, NOEUD, true, 'Le nœud en entier, sans aide. Attention, il y a deux ronds : choisis le bon.', 'Tu as fait tout le nœud. Il ne reste qu’à essayer sur tes chaussures !')
    ] });

  /* ───────── 2. je prépare mon cartable ───────── */
  M.JOURS = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi'];
  M.SEMAINE = ['lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi', 'dimanche'];
  M.EMPLOI = { lundi: ['francais', 'maths', 'sport'], mardi: ['maths', 'anglais', 'musique'], mercredi: ['francais', 'dessin'], jeudi: ['maths', 'sciences', 'piscine'], vendredi: ['francais', 'biblio', 'sport'] };
  M.MATIERES = {
    francais: { mot: 'Français', img: 'cahierRouge', objet: 'Cahier de français' }, maths: { mot: 'Maths', img: 'cahierBleu', objet: 'Cahier de maths' },
    sport: { mot: 'Sport', img: 'baskets', objet: 'Les baskets' }, anglais: { mot: 'Anglais', img: 'cahierViolet', objet: 'Cahier d’anglais' },
    musique: { mot: 'Musique', img: 'flute', objet: 'La flûte' }, dessin: { mot: 'Dessin', img: 'peinture', objet: 'La peinture' },
    sciences: { mot: 'Sciences', img: 'cahierVert', objet: 'Cahier de sciences' }, piscine: { mot: 'Piscine', img: 'sacPiscine', objet: 'Le sac de piscine' },
    biblio: { mot: 'Biblio', img: 'livre', objet: 'Le livre à rendre' }
  };
  M.lendemain = function (jour) { return M.SEMAINE[(M.SEMAINE.indexOf(jour) + 1) % 7]; };
  function cartable(auj, montre) {
    return function (rnd) {
      var demain = M.lendemain(auj), cours = M.EMPLOI[demain], autres = Object.keys(M.MATIERES).filter(function (m) { return cours.indexOf(m) < 0; });
      var pieces = [pc('trousse', 'La trousse', 'cartable'), pc('agenda', 'L’agenda', 'cartable')];
      cours.forEach(function (m) { pieces.push(pc(M.MATIERES[m].img, M.MATIERES[m].objet, 'cartable')); });
      tire(autres, 3, rnd).forEach(function (m) { pieces.push(pc(M.MATIERES[m].img, M.MATIERES[m].objet, null, { aide: 'Pas de ' + M.MATIERES[m].mot.toLowerCase() + ' ' + demain + '. Relis l’emploi du temps.' })); });
      var jouet = un([['console', 'La console', 'La console reste à la maison.'], ['doudou', 'Le doudou', 'Le doudou attend à la maison, bien au chaud.'], ['voiture', 'La petite voiture', 'Les jouets restent à la maison.']], rnd);
      pieces.push(pc(jouet[0], jouet[1], null, { aide: jouet[2] }));
      return { t: 'depose', forme: 'sac', direct: true, auj: auj, demain: demain, panneau: { p: 'emploi', auj: auj, montre: montre ? demain : '' }, zones: [zn('cartable', 'Le cartable')], pieces: M.melange(pieces, rnd),
        txt: montre ? 'Demain, c’est ' + demain + '. Lis l’emploi du temps et mets dans le cartable ce qu’il faut.' : 'Aujourd’hui, c’est ' + auj + '. Prépare le cartable de Mila pour demain.',
        savoir: 'Pour ' + demain + ' : ' + cours.map(function (m) { return M.MATIERES[m].mot.toLowerCase(); }).join(', ') + ', et toujours la trousse et l’agenda.' };
    };
  }
  M.MISSIONS[7].push({ id: 'cartable', nom: 'Je prépare mon cartable', ico: 'cartable', teinte: '#d6e8ff',
    retenir: 'le cartable se prépare la veille, en lisant l’emploi du temps du lendemain.',
    defi: 'Ce soir, prépare ton vrai cartable pour demain en regardant ton emploi du temps, puis pose-le près de la porte.',
    manches: [cartable('dimanche', true), cartable('lundi', false), cartable('mercredi', false), cartable('jeudi', false)] });

  /* ───────── 3. j'organise ma semaine ───────── */
  var CARTES = {
    judo: ['judo', 'Judo'], piscine: ['piscine', 'Piscine'], musique: ['musique', 'Musique'], anniversaire: ['anniversaire', 'La fête'],
    poesie: ['poesie', 'Poésie', 'devoir'], dictee: ['dictee', 'Dictée', 'devoir'], maths: ['maths', 'Maths', 'devoir'], lecture: ['lecture', 'Lecture', 'devoir'],
    jeu: ['jeuLibre', 'Jeu libre'], velo: ['velo', 'Vélo'], ecran: ['ecran', 'Dessin animé']
  };
  function planning(txt, jours, cap, cartes, regles, savoir) {
    return function (rnd) {
      return { t: 'depose', forme: 'colonnes', direct: false, txt: txt, savoir: savoir, zones: jours.map(function (j) { return { id: j, mot: j.charAt(0).toUpperCase() + j.slice(1), cap: cap }; }),
        pieces: M.melange(cartes.map(function (c) { var x = CARTES[c], p = { id: c, img: x[0], mot: x[1] }; if (x[2]) p.fam = x[2]; return p; }), rnd),
        regles: [{ r: 'tous', aide: 'Il reste des cartes à placer dans la semaine.' }].concat(regles) };
    };
  }
  function fixe(c, jour) { return { r: 'dans', p: c, z: [jour], dit: CARTES[c][1] + ' : c’est le ' + jour + '.', aide: CARTES[c][1] + ', c’est le ' + jour + ', pas un autre jour.' }; }
  function pour(c, jour) { return { r: 'avant', p: c, z: jour, dit: CARTES[c][1] + ' pour ' + jour + ' : à faire avant.', aide: CARTES[c][1] + ', c’est pour ' + jour + ' : place cette carte un jour d’avant.' }; }
  var UN_DEVOIR = { r: 'famMax', fam: 'devoir', n: 1, dit: 'Un seul devoir par jour.', aide: 'Deux devoirs le même jour, c’est trop. Répartis-les.' };
  M.MISSIONS[7].push({ id: 'semaine', nom: 'J’organise ma semaine', ico: 'semaine', teinte: '#ffe4c2',
    retenir: 'on place d’abord ce qui a un jour fixe, puis les devoirs avant le jour où il faut les rendre, et on garde du temps libre.',
    defi: 'Dessine ta semaine sur une feuille : tes activités, tes devoirs, et un moment rien que pour jouer.',
    manches: [
      planning('Glisse chaque carte sur un jour en respectant les règles, puis valide.', ['lundi', 'mardi', 'mercredi'], 1, ['judo', 'poesie', 'jeu'], [fixe('judo', 'mercredi'), pour('poesie', 'mercredi')], 'Le judo a son jour. La poésie se prépare avant de la réciter.'),
      planning('Une case par jour. Lis bien les règles : où peut aller la dictée ?', ['lundi', 'mardi', 'mercredi', 'jeudi'], 1, ['piscine', 'anniversaire', 'dictee', 'velo'], [fixe('piscine', 'mardi'), fixe('anniversaire', 'mercredi'), pour('dictee', 'jeudi')], 'Mardi et mercredi étaient pris : il ne restait que lundi pour la dictée.'),
      planning('Deux cases par jour, et plus de règles. Organise la semaine de Mila.', M.JOURS, 2, ['judo', 'musique', 'poesie', 'maths', 'lecture', 'jeu', 'ecran'],
        [fixe('judo', 'mercredi'), fixe('musique', 'vendredi'), pour('poesie', 'jeudi'), pour('maths', 'mercredi'), UN_DEVOIR], 'Les devoirs sont répartis, et il reste du temps pour jouer.'),
      planning('La grande semaine ! Attention : le soir du judo, on rentre tard.', M.JOURS, 2, ['judo', 'piscine', 'dictee', 'poesie', 'maths', 'lecture', 'jeu', 'velo'],
        [fixe('judo', 'mercredi'), fixe('piscine', 'jeudi'), pour('dictee', 'vendredi'), pour('poesie', 'mercredi'), pour('maths', 'jeudi'), UN_DEVOIR,
          { r: 'famPas', fam: 'devoir', z: 'mercredi', dit: 'Pas de devoir le jour du judo.', aide: 'Le mercredi, il y a judo : pas de devoir ce jour-là.' }], 'Une semaine bien organisée : rien n’est oublié, rien n’est fait à la dernière minute.')
    ] });

  /* ───────── 4. l'étiquette de lavage ───────── */
  M.SYMBOLES = { lave30: 'Laver à 30 degrés', lave40: 'Laver à 40 degrés', lave60: 'Laver à 60 degrés', laveMain: 'Laver à la main', lavePas: 'Ne pas laver à l’eau',
    secheOui: 'Sèche-linge permis', sechePas: 'Pas de sèche-linge', ferOui: 'Repassage permis', ferPas: 'Pas de repassage', javelPas: 'Ne pas blanchir' };
  M.CHALEUR = { lave30: 30, lave40: 40, lave60: 60 };
  function symboles(txt, ids, savoir) {
    return function (rnd) {
      var items = [];
      ids.forEach(function (id, k) { items.push({ id: id, img: id, mot: 'Un symbole', k: k, cote: 'g' }); });
      M.melange(ids, rnd).forEach(function (id) { items.push({ id: 'sens-' + id, mot: M.SYMBOLES[id], k: ids.indexOf(id), cote: 'd' }); });
      return { t: 'relier', forme: 'colonnes', txt: txt, savoir: savoir, aide: 'Ce n’est pas ce que veut dire ce symbole. Observe : la cuvette, c’est le lavage ; le carré avec un rond, le sèche-linge ; le fer, le repassage ; le triangle, blanchir.', items: items };
    };
  }
  var OUI_NON = function (bon) { return [{ id: 'oui', mot: 'Oui' }, { id: 'non', mot: 'Non' }].map(function (o) { o.ok = o.id === bon; return o; }); };
  function machine(txt, vet, mot, etiquette, savoir) {
    var chaud = 0, main = etiquette.indexOf('laveMain') >= 0, boutons = [];
    etiquette.forEach(function (s) { if (M.CHALEUR[s]) chaud = M.CHALEUR[s]; });
    boutons.push({ id: 'lavage', mot: 'Lavage', options: [{ id: 'machine', mot: 'En machine', ok: !main }, { id: 'main', mot: 'À la main', ok: main }], aide: main ? 'La main dans la cuvette : ce vêtement se lave à la main.' : 'Il y a un nombre dans la cuvette : ce vêtement va en machine.' });
    if (chaud) boutons.push({ id: 'chaleur', mot: 'Température', options: [30, 40, 60].map(function (c) { return { id: 'c' + c, mot: c + '°', ok: c <= chaud }; }), aide: 'Trop chaud ! Le nombre dans la cuvette est un maximum : ' + chaud + ' degrés, pas plus.' });
    if (etiquette.indexOf('secheOui') >= 0 || etiquette.indexOf('sechePas') >= 0) boutons.push({ id: 'seche', mot: 'Sèche-linge ?', options: OUI_NON(etiquette.indexOf('secheOui') >= 0 ? 'oui' : 'non'), aide: etiquette.indexOf('secheOui') >= 0 ? 'Le rond dans le carré n’est pas barré : le sèche-linge est permis.' : 'Le rond dans le carré est barré : pas de sèche-linge.' });
    if (etiquette.indexOf('ferOui') >= 0 || etiquette.indexOf('ferPas') >= 0) boutons.push({ id: 'fer', mot: 'Repassage ?', options: OUI_NON(etiquette.indexOf('ferOui') >= 0 ? 'oui' : 'non'), aide: etiquette.indexOf('ferOui') >= 0 ? 'Le fer n’est pas barré : on peut repasser.' : 'Le fer est barré : on ne repasse pas.' });
    return { t: 'reglage', txt: txt, savoir: savoir, panneau: { p: 'etiquette', img: vet, mot: mot, symboles: etiquette }, boutons: boutons };
  }
  var LINGE = [['tshirtVert', 'Le T-shirt', 'lave40'], ['jean', 'Le jean', 'lave40'], ['chaussettes', 'Les chaussettes', 'lave60'], ['serviette', 'La serviette', 'lave60'], ['pullLaine', 'Le pull en laine', 'laveMain'], ['robe', 'La robe fragile', 'lave30'], ['doudou', 'Le doudou', 'lave30']];
  M.LINGE = LINGE;
  M.MISSIONS[7].push({ id: 'lavage', nom: 'L’étiquette de lavage', ico: 'machine', teinte: '#dcefff',
    retenir: 'chaque vêtement a son étiquette : le nombre dans la cuvette est la température à ne pas dépasser.',
    defi: 'Cherche l’étiquette de ton T-shirt préféré. À combien de degrés se lave-t-il ? A-t-il droit au sèche-linge ?',
    manches: [
      symboles('Relie chaque symbole à ce qu’il veut dire.', ['lave30', 'laveMain', 'sechePas', 'ferPas'], 'La cuvette : le lavage. Le carré avec un rond : le sèche-linge. Le fer : le repassage. Une croix : interdit !'),
      symboles('Encore cinq symboles. Relie-les à leur sens.', ['lave40', 'lavePas', 'secheOui', 'ferOui', 'javelPas'], 'Le triangle parle des produits qui blanchissent, comme l’eau de Javel. Barré : on n’en met pas.'),
      machine('Voici l’étiquette du T-shirt. Règle chaque bouton comme elle le dit, puis valide.', 'tshirtVert', 'Le T-shirt en coton', ['lave40', 'secheOui', 'ferOui'], 'En machine, à 40 degrés au maximum. Sèche-linge et fer permis.'),
      machine('Et pour le pull en laine ? Lis bien son étiquette.', 'pullLaine', 'Le pull en laine', ['laveMain', 'sechePas', 'ferPas'], 'La laine est fragile : à la main, sans sèche-linge, sans fer. Sinon le pull rétrécit !'),
      function (rnd) {
        return { t: 'depose', forme: 'sac', direct: true, txt: 'On lance une machine à 40 degrés. Mets dedans seulement le linge qui le supporte.', savoir: 'À 40 degrés : tout ce qui supporte 40 ou plus. Le reste attend une lessive plus douce.',
          zones: [zn('machine', 'La machine à 40°')],
          pieces: M.melange(LINGE.map(function (l) {
            var c = M.CHALEUR[l[2]] || 0, p = pc(l[0], l[1], c >= 40 ? 'machine' : null, { badge: l[2] });
            if (c < 40) p.aide = l[2] === 'laveMain' ? l[1] + ' se lave à la main : pas de machine.' : l[1] + ' supporte 30 degrés au maximum : 40, c’est trop chaud.';
            return p;
          }), rnd) };
      }
    ] });

  /* ───────── 5. la liste de courses ───────── */
  M.RAYONS = { fruits: zn('rayonFruits', 'Fruits et légumes'), pain: zn('rayonPain', 'Boulangerie'), frais: zn('rayonFrais', 'Frais'), surgeles: zn('rayonSurgeles', 'Surgelés'), epicerie: zn('rayonEpicerie', 'Épicerie'), hygiene: zn('rayonHygiene', 'Hygiène') };
  M.PARCOURS = ['fruits', 'pain', 'frais', 'hygiene', 'epicerie', 'surgeles'];      // le chemin de l'entrée à la caisse
  M.PRODUITS = {
    pomme: ['Pommes', 'fruits'], banane: ['Bananes', 'fruits'], carotte: ['Carottes', 'fruits'], salade: ['Salade', 'fruits'], tomate: ['Tomates', 'fruits'],
    baguette: ['Baguette', 'pain'], croissant: ['Croissants', 'pain'],
    lait: ['Lait frais', 'frais'], yaourt: ['Yaourts', 'frais'], fromage: ['Fromage', 'frais'], beurre: ['Beurre', 'frais'],
    pates: ['Pâtes', 'epicerie'], riz: ['Riz', 'epicerie'], confiture: ['Confiture', 'epicerie'], cereales: ['Céréales', 'epicerie'],
    savon: ['Savon', 'hygiene'], shampoing: ['Shampoing', 'hygiene'], dentifrice: ['Dentifrice', 'hygiene'], papierToilette: ['Papier toilette', 'hygiene'],
    glace: ['Glace', 'surgeles'], petitsPois: ['Petits pois surgelés', 'surgeles']
  };
  var AIDE_RAYON = { fruits: 'les fruits et légumes', pain: 'la boulangerie', frais: 'le rayon frais, au froid', surgeles: 'les surgelés, dans les congélateurs', epicerie: 'l’épicerie, avec les paquets et les bocaux', hygiene: 'le rayon hygiène, pour se laver' };
  function produitsDe(rayons, rnd) { return rayons.map(function (r) { return un(Object.keys(M.PRODUITS).filter(function (p) { return M.PRODUITS[p][1] === r; }), rnd); }); }
  function zonesPlan() { return ['fruits', 'pain', 'frais', 'surgeles', 'epicerie', 'hygiene'].map(function (r) { return Object.assign({ rayon: r }, M.RAYONS[r]); }); }
  function courses(txt, n, savoir) {
    return function (rnd) {
      var rayons = tire(M.PARCOURS, Math.min(n, 6), rnd), ids = produitsDe(rayons, rnd), k = 0;
      while (ids.length < n && k++ < 40) { var p = un(Object.keys(M.PRODUITS), rnd); if (ids.indexOf(p) < 0) ids.push(p); }
      return { t: 'depose', forme: 'plan', direct: true, txt: txt, savoir: savoir, zones: zonesPlan(),
        pieces: M.melange(ids.map(function (id) { var x = M.PRODUITS[id]; return pc(id, x[0], M.RAYONS[x[1]].id, { aide: x[0] + ' : cherche ' + AIDE_RAYON[x[1]] + '.' }); }), rnd) };
    };
  }
  function chemin(txt, n, savoir) {
    return function (rnd) {
      var rayons = M.PARCOURS.filter(function (r) { return this.indexOf(r) >= 0; }, tire(M.PARCOURS, n, rnd)), ids = produitsDe(rayons, rnd);
      return suite(txt, ids.map(function (id) { return [id, M.PRODUITS[id][0]]; }), savoir, false, { panneau: { p: 'plan' }, rayons: rayons })(rnd);
    };
  }
  M.MISSIONS[7].push({ id: 'courses', nom: 'La liste de courses', ico: 'chariot', teinte: '#e2f4d2',
    retenir: 'avec une liste, on n’oublie rien ; en suivant le plan du magasin, on ne fait pas demi-tour.',
    defi: 'Aux prochaines courses, c’est toi qui tiens la liste : trouve trois produits et barre-les.',
    manches: [
      courses('Voici le plan du magasin. Glisse chaque produit de la liste dans son rayon.', 4, 'Chaque produit a son rayon : les panneaux aident à s’y retrouver.'),
      courses('La liste est plus longue. Dans quel rayon trouve-t-on chaque produit ?', 6, 'Le frais est au froid, les surgelés dans les congélateurs, l’épicerie sur les étagères.'),
      chemin('Suis les flèches du plan. Range la liste dans l’ordre du chemin, puis valide.', 4, 'Dans l’ordre du chemin, on traverse le magasin une seule fois.'),
      chemin('Cinq produits cette fois. Dans quel ordre les prend-on sans faire demi-tour ?', 5, 'On prend toujours les surgelés en dernier : ils restent froids jusqu’à la maison.'),
      function (rnd) {
        var ids = tire(Object.keys(M.PRODUITS), 5, rnd), oubli = un(ids, rnd), faux = tire(ids.filter(function (i) { return i !== oubli; }), 2, rnd);
        return { t: 'choix', tuiles: true, txt: 'Avant la caisse, on vérifie. Compare la liste et le chariot : qu’a-t-on oublié ?', savoir: 'Vérifier sa liste avant de payer : rien n’est oublié !',
          panneau: { p: 'listes', liste: ids, chariot: M.melange(ids.filter(function (i) { return i !== oubli; }), rnd) },
          options: M.melange([oubli].concat(faux), rnd).map(function (id) { return id === oubli ? { id: id, img: id, mot: M.PRODUITS[id][0], ok: true } : { id: id, img: id, mot: M.PRODUITS[id][0], aide: M.PRODUITS[id][0] + ' : c’est déjà dans le chariot. Compare ligne par ligne.' }; }) };
      }
    ] });

  /* ───────── 6. je plie et je range ───────── */
  var PLIS = {
    tshirt: [{ txt: 'Rabats la manche gauche vers le milieu du T-shirt.', de: [20, 32], vers: [60, 40], faux: [[20, 86]], aide: 'La manche se rabat vers le milieu.' },
      { txt: 'Rabats l’autre manche vers le milieu.', de: [100, 32], vers: [60, 40], faux: [[100, 86]], aide: 'Cette manche aussi vient au milieu.' },
      { txt: 'Plie le bas du T-shirt vers le haut.', de: [60, 88], vers: [60, 20], faux: [[104, 60]], aide: 'Le bas remonte jusqu’au col.' }],
    serviette: [{ txt: 'Plie la serviette en deux : amène le bord gauche sur le bord droit.', de: [16, 50], vers: [104, 50], faux: [[16, 12]], aide: 'Bord contre bord : le gauche va sur le droit.' },
      { txt: 'Encore en deux : amène le bas sur le haut.', de: [83, 86], vers: [83, 14], faux: [[28, 86]], aide: 'Le bas remonte sur le haut.' },
      { txt: 'Une dernière fois : le bord gauche sur le bord droit.', de: [62, 31], vers: [104, 31], faux: [[62, 80]], aide: 'Bord contre bord, encore une fois.' }],
    pantalon: [{ txt: 'Pose une jambe du pantalon sur l’autre.', de: [26, 88], vers: [94, 88], faux: [[26, 14]], aide: 'La jambe gauche se pose sur la jambe droite.' },
      { txt: 'Plie en deux : remonte le bas vers la ceinture.', de: [83, 90], vers: [76, 14], faux: [[30, 50]], aide: 'Le bas des jambes monte jusqu’à la ceinture.' },
      { txt: 'Encore une fois, pour qu’il tienne dans le tiroir.', de: [78, 50], vers: [76, 14], faux: [[110, 86]], aide: 'On replie encore vers la ceinture.' }]
  };
  M.MISSIONS[7].push({ id: 'plier', nom: 'Je plie et je range', ico: 'tshirtPlie', teinte: '#ffe0e0',
    retenir: 'les manches d’abord, puis en deux : un linge bien plié prend moins de place et ne se froisse pas.',
    defi: 'Plie trois de tes T-shirts comme dans le jeu, et range-les dans ton tiroir.',
    manches: [
      geste('tshirt', 0, PLIS.tshirt, false, 'Plions un T-shirt. Fais glisser le point jusqu’au rond.', 'Les deux manches, puis le bas vers le haut : le T-shirt est plié.'),
      geste('serviette', 0, PLIS.serviette, false, 'Au tour de la serviette de bain.', 'En deux, encore en deux, et encore : la serviette tient sur l’étagère.'),
      suite('Remets les étapes du pliage du T-shirt dans l’ordre, puis valide.', [['g-tshirt-0', 'À plat'], ['g-tshirt-1', 'Une manche'], ['g-tshirt-2', 'L’autre manche'], ['g-tshirt-3', 'Plié en deux']], 'À plat, une manche, l’autre manche, et on plie en deux.', false),
      geste('pantalon', 0, PLIS.pantalon, true, 'Le pantalon, sans aide. Il y a deux ronds : choisis le bon.', 'Jambe sur jambe, puis en deux, et encore en deux.'),
      function (rnd) {
        return { t: 'depose', forme: 'bacs', direct: true, txt: 'Tout est plié. Range chaque pile dans le bon tiroir.', savoir: 'Chaque sorte de vêtement a son tiroir : le matin, on trouve tout de suite.',
          zones: [zn('tiroirTshirts', 'T-shirts'), zn('tiroirPantalons', 'Pantalons'), zn('tiroirPulls', 'Pulls'), zn('tiroirChaussettes', 'Chaussettes')],
          pieces: M.melange([pc('tshirtBleu', 'T-shirt bleu', 'tiroirTshirts'), pc('tshirtJaune', 'T-shirt jaune', 'tiroirTshirts'), pc('jean', 'Jean', 'tiroirPantalons'), pc('pantalonNoir', 'Pantalon gris', 'tiroirPantalons'),
            pc('pull', 'Pull vert', 'tiroirPulls'), pc('pullRouge', 'Pull rouge', 'tiroirPulls'), pc('chaussettes', 'Chaussettes', 'tiroirChaussettes'), pc('chaussettesNoires', 'Chaussettes grises', 'tiroirChaussettes')].map(function (p) { p.aide = 'Lis les étiquettes des tiroirs : ce n’est pas le bon.'; return p; }), rnd) };
      }
    ] });

  /* ───────── 7. je prépare un goûter ───────── */
  M.ALIMENTS = {
    pomme: ['Pomme', 'fruit'], banane: ['Banane', 'fruit'], clementine: ['Clémentine', 'fruit'], raisin: ['Raisin', 'fruit'], fraises: ['Fraises', 'fruit'], compote: ['Compote', 'fruit'],
    tartine: ['Tartine', 'cereale'], cereales: ['Céréales', 'cereale'], baguette: ['Pain', 'cereale'],
    yaourt: ['Yaourt', 'lait'], fromage: ['Fromage', 'lait'], lait: ['Verre de lait', 'lait'],
    eau: ['Eau', 'eau'],
    soda: ['Soda', 'sucre'], bonbons: ['Bonbons', 'sucre'], chips: ['Chips', 'sucre'], chocolat: ['Chocolat', 'sucre'], patisserie: ['Gâteau à la crème', 'sucre'], jus: ['Jus de fruits', 'sucre']
  };
  var FAMILLES = { fruit: zn('famFruits', 'Fruits'), cereale: zn('famCereales', 'Pain, céréales'), lait: zn('famLait', 'Laitages'), sucre: zn('famSucre', 'Pour les fêtes') };
  var AIDE_FAM = { fruit: 'C’est un fruit.', cereale: 'C’est fait avec des céréales, comme le pain.', lait: 'C’est fait avec du lait.', sucre: 'C’est très sucré, ou très gras et salé : on le garde pour les fêtes.' };
  function aliment(id) { var a = M.ALIMENTS[id]; return { id: id, img: id, mot: a[0], fam: a[1] }; }
  function goute(txt, ids, cap, sucreMax, savoir) {
    return function (rnd) {
      var regles = [
        { r: 'fam', fam: 'fruit', z: 'plateau', min: 1, max: 2, dit: 'Un fruit.', aide: 'Il faut un fruit sur le plateau (un ou deux, pas plus).' },
        { r: 'fam', fam: 'cereale', z: 'plateau', min: 1, max: 1, dit: 'Du pain ou des céréales.', aide: 'Il faut du pain ou des céréales (une seule fois) : ça donne de l’énergie.' },
        { r: 'fam', fam: 'lait', z: 'plateau', min: 1, max: 1, dit: 'Un laitage.', aide: 'Il faut un laitage, un seul : yaourt, fromage ou lait.' },
        { r: 'fam', fam: 'eau', z: 'plateau', min: 1, max: 1, dit: 'De l’eau.', aide: 'Et pour boire ? De l’eau !' },
        { r: 'fam', fam: 'sucre', z: 'plateau', min: 0, max: sucreMax, dit: sucreMax ? 'Un seul produit sucré, au plus.' : 'Rien de trop sucré.', aide: sucreMax ? 'Un produit sucré, d’accord, mais un seul.' : 'Trop sucré pour un goûter de tous les jours. Enlève-le du plateau.' }];
      return { t: 'depose', forme: 'colonnes', direct: false, txt: txt, savoir: savoir, zones: [{ id: 'plateau', img: 'plateau', mot: 'Le plateau du goûter', cap: cap }], pieces: M.melange(ids.map(aliment), rnd), regles: regles };
    };
  }
  M.MISSIONS[7].push({ id: 'gouter', nom: 'Je prépare mon goûter', ico: 'tartine', teinte: '#fff0c4',
    retenir: 'un bon goûter : un fruit, du pain ou des céréales, un laitage et de l’eau. Les sucreries, c’est pour les fêtes.',
    defi: 'Prépare ton goûter tout seul : un fruit lavé, une tartine, un laitage et un verre d’eau. Et range après !',
    manches: [
      function (rnd) {
        var ids = tire(['pomme', 'banane', 'clementine', 'raisin'], 2, rnd).concat(tire(['tartine', 'cereales', 'baguette'], 2, rnd), tire(['yaourt', 'fromage', 'lait'], 2, rnd), tire(['soda', 'bonbons', 'chips', 'patisserie'], 2, rnd));
        return { t: 'depose', forme: 'bacs', direct: true, txt: 'Range chaque aliment dans sa famille.', savoir: 'Fruits, céréales, laitages : les trois familles d’un bon goûter.',
          zones: ['fruit', 'cereale', 'lait', 'sucre'].map(function (f) { return FAMILLES[f]; }), pieces: M.melange(ids.map(function (id) { var a = aliment(id); a.z = FAMILLES[a.fam].id; a.aide = AIDE_FAM[a.fam]; return a; }), rnd) };
      },
      goute('Compose un goûter équilibré sur le plateau en suivant la recette, puis valide.', ['pomme', 'tartine', 'yaourt', 'eau', 'soda', 'bonbons', 'chips'], 4, 0, 'Un fruit, une tartine, un yaourt et de l’eau : le plein d’énergie jusqu’au dîner.'),
      suite('Tartine au fromage frais et aux fraises. On lave les fraises avant de tartiner. Remets les étapes dans l’ordre.', [['mains', 'Je me lave les mains'], ['fraises', 'Je lave les fraises'], ['couteau', 'Je tartine le fromage'], ['tartineFraises', 'Je pose les fraises'], ['eponge', 'Je range et j’essuie']], 'Les mains d’abord, le rangement à la fin : un vrai cuisinier !', false),
      goute('Plus de pain aujourd’hui ! Compose un autre goûter avec ce qu’il y a.', ['banane', 'clementine', 'cereales', 'lait', 'fromage', 'eau', 'jus', 'chocolat', 'patisserie'], 5, 1, 'Il y a plusieurs bons goûters possibles : l’important, c’est l’équilibre.')
    ] });

  /* ───────── 8. je trie et je sors les poubelles ───────── */
  var BACS = { jaune: zn('bacJaune', 'Emballages, papiers'), verre: zn('bacVerre', 'Verre'), compost: zn('compost', 'Compost'), gris: zn('bacGris', 'Le reste'), piles: zn('bornePiles', 'Piles, ampoules') };
  var DECHETS = {
    bouteillePlastique: ['Bouteille en plastique', 'jaune'], carton: ['Carton', 'jaune'], conserve: ['Boîte de conserve', 'jaune'], brique: ['Brique de lait', 'jaune'], journal: ['Journal', 'jaune'], potYaourt: ['Pot de yaourt', 'jaune'],
    bocal: ['Bocal en verre', 'verre'], bouteilleVerre: ['Bouteille en verre', 'verre'],
    epluchures: ['Épluchures', 'compost'], trognon: ['Trognon de pomme', 'compost'], coquille: ['Coquille d’œuf', 'compost'], sachetThe: ['Sachet de thé en papier', 'compost'],
    mouchoir: ['Mouchoir sale', 'gris'], eponge: ['Vieille éponge', 'gris'], brosseDents: ['Vieille brosse à dents', 'gris'],
    pile: ['Pile', 'piles'], ampoule: ['Ampoule', 'piles']
  };
  M.DECHETS = DECHETS;
  var AIDE_BAC = { jaune: 'c’est un emballage ou du papier : bac jaune.', verre: 'c’est du verre : dans le conteneur à verre.', compost: 'ça vient d’une plante ou d’un œuf : au compost.', gris: 'ça ne se recycle pas : dans le bac gris.', piles: 'c’est dangereux pour la nature : à rapporter au magasin, dans la borne.' };
  function trie(txt, bacs, parBac, savoir) {
    return function (rnd) {
      var ids = [];
      // un mouchoir en papier peut aussi aller au compost : on ne le propose pas quand ce bac est là
      bacs.forEach(function (b, i) { ids = ids.concat(tire(Object.keys(DECHETS).filter(function (d) { return DECHETS[d][1] === b && !(d === 'mouchoir' && bacs.indexOf('compost') >= 0); }), parBac[i], rnd)); });
      return { t: 'depose', forme: 'bacs', direct: true, txt: txt, savoir: savoir, zones: bacs.map(function (b) { return BACS[b]; }),
        pieces: M.melange(ids.map(function (id) { var x = DECHETS[id]; return pc(id, x[0], BACS[x[1]].id, { aide: x[0] + ' : ' + AIDE_BAC[x[1]] }); }), rnd) };
    };
  }
  // le camion passe le matin : on sort le bac la veille au soir
  M.COLLECTE = { mardi: 'gris', mercredi: 'jaune', vendredi: 'gris' };
  M.bacDuSoir = function (jour) { return M.COLLECTE[M.lendemain(jour)] || 'aucun'; };
  var MOT_BAC = { jaune: 'Le bac jaune', gris: 'Le bac gris', aucun: 'Aucun bac ce soir' }, IMG_BAC = { jaune: 'bacJaune', gris: 'bacGris', aucun: 'nuit' };
  function sortie(soirs) {
    return function (rnd) {
      var auj = un(soirs, rnd), bon = M.bacDuSoir(auj), dem = M.lendemain(auj);
      return { t: 'choix', tuiles: true, auj: auj, txt: 'Le camion passe le matin : on sort le bac la veille au soir. On est ' + auj + ' soir. Que sort-on ?',
        savoir: bon === 'aucun' ? 'Demain, ' + dem + ', aucun camion ne passe : on ne sort rien.' : 'Demain, ' + dem + ', c’est le camion du bac ' + bon + ' : on le sort ce soir.',
        panneau: { p: 'collecte', auj: auj },
        options: ['jaune', 'gris', 'aucun'].map(function (b) { return b === bon ? { id: b, img: IMG_BAC[b], mot: MOT_BAC[b], ok: true } : { id: b, img: IMG_BAC[b], mot: MOT_BAC[b], aide: 'Regarde la case de demain, ' + dem + ' : quel camion passe ?' }; }) };
    };
  }
  M.MISSIONS[7].push({ id: 'poubelles', nom: 'Je trie les poubelles', ico: 'bacJaune', teinte: '#fff3b0',
    retenir: 'emballages et papiers dans le bac jaune, le verre à part, les épluchures au compost ; et on sort le bac la veille du camion.',
    defi: 'Demande quel jour passe le camion du bac jaune chez toi, et aide à sortir le bac la veille au soir.',
    manches: [
      trie('Trie les déchets : glisse chacun dans le bon bac.', ['jaune', 'verre', 'gris'], [3, 2, 2], 'Emballages au bac jaune, verre dans son conteneur. La couleur des bacs peut changer d’une ville à l’autre.'),
      trie('Deux bacs de plus : le compost, et la borne des piles.', ['jaune', 'verre', 'compost', 'gris', 'piles'], [2, 1, 2, 1, 2], 'Les piles et les ampoules ne vont jamais à la poubelle : on les rapporte au magasin.'),
      sortie(['mardi']), sortie(['lundi', 'jeudi']), sortie(['mercredi', 'vendredi', 'dimanche'])
    ] });

  /* ───────── 9. le tableau des tâches ───────── */
  var TACHES = { table: ['table', 'La table'], arroser: ['arrosoir', 'Arroser'], chat: ['gamelle', 'Le chat'], poubelle: ['bacGris', 'La poubelle'], cuisine: ['marmite', 'Cuisiner'], repasser: ['ferRepasser', 'Repasser'],
    aspirateur: ['aspirateur', 'Aspirer'], vaisselle: ['laveVaisselle', 'Vaisselle'], lit: ['faireLit', 'Les lits'], etendre: ['fil', 'Étendre'], courrier: ['courrier', 'Le courrier'], balai: ['balai', 'Balayer'] };
  function repartir(txt, qui, cap, taches, regles, savoir) {
    return function (rnd) {
      return { t: 'depose', forme: 'colonnes', direct: false, txt: txt, savoir: savoir, zones: qui.map(function (q) { return { id: q, tete: q, mot: M.NOMS[q], cap: cap }; }),
        pieces: M.melange(taches.map(function (t) { return { id: t, img: TACHES[t][0], mot: TACHES[t][1] }; }), rnd),
        regles: [{ r: 'tous', aide: 'Il reste des tâches : toutes doivent être faites par quelqu’un.' }, { r: 'chacun', min: cap, max: cap, dit: 'Chacun fait ' + cap + ' tâche' + (cap > 1 ? 's' : '') + '.', aide: 'Ce n’est pas équitable : tout le monde doit en avoir autant.' }].concat(regles) };
    };
  }
  function pasPour(t, qui, dit, aide) { return { r: 'pasDans', p: t, z: qui, dit: dit, aide: aide }; }
  var SERVICES = [
    [['maman', 'sacCourses', 'mila'], 'Maman rentre avec des sacs très lourds. Que fait Mila ?', 'Je l’aide à porter un sac.', ['Je continue mon jeu.', 'Aider sans qu’on le demande, c’est ça, rendre service.'], ['Je lui dis de se dépêcher.', 'Ce n’est pas gentil : Maman a besoin d’aide.']],
    [['noe', 'manteau', 'mila'], 'Noé n’arrive pas à fermer son manteau. Que fait Mila ?', 'Je lui montre comment faire.', ['Je me moque de lui.', 'Se moquer fait de la peine. Mila a appris, elle aussi.'], ['Je pars sans lui.', 'Noé resterait tout seul. Un coup de main, et on part ensemble.']],
    [['papa', 'table', 'mila'], 'Papa met la table tout seul et il est en retard. Que fait Mila ?', 'J’apporte les verres et les couverts.', ['J’attends que ce soit prêt.', 'À deux, la table est mise deux fois plus vite.'], ['Je demande ce qu’on mange.', 'Papa a surtout besoin d’un coup de main.']],
    [['mamie', 'lunettesSoleil', 'mila'], 'Mamie cherche ses lunettes partout. Que fait Mila ?', 'Je l’aide à chercher.', ['Je ris parce qu’elle cherche.', 'Ce n’est pas drôle pour Mamie. Chercher à deux va plus vite.'], ['Je monte dans ma chambre.', 'Mamie a besoin de toi : aide-la à chercher.']]
  ];
  function service(rnd) {
    var s = un(SERVICES, rnd);
    return { t: 'choix', txt: s[1], savoir: 'Rendre service, c’est aider sans attendre qu’on le demande. Et ça fait plaisir aux deux !', panneau: { p: 'duo', duo: s[0] },
      options: M.melange([{ id: 'a', mot: s[2], ok: true }, { id: 'b', mot: s[3][0], aide: s[3][1] }, { id: 'c', mot: s[4][0], aide: s[4][1] }], rnd) };
  }
  M.MISSIONS[7].push({ id: 'taches', nom: 'Le tableau des tâches', ico: 'tableauTaches', teinte: '#e6dcff',
    retenir: 'dans une famille, chacun fait sa part, selon son âge : c’est plus juste, et ça va plus vite.',
    defi: 'Fabrique un tableau des tâches pour ta famille, et choisis deux tâches pour toi cette semaine.',
    manches: [
      repartir('Partage les tâches entre Mila et Noé : autant chacun. Lis les règles, puis valide.', ['mila', 'noe'], 2, ['table', 'arroser', 'chat', 'poubelle'],
        [pasPour('poubelle', ['noe'], 'La poubelle est trop lourde pour Noé.', 'La poubelle est trop lourde pour Noé, qui a quatre ans.')], 'Deux tâches chacun, et à chacun selon ses forces : c’est équitable.'),
      service,
      repartir('Toute la famille s’y met : huit tâches, deux pour chacun.', ['papa', 'maman', 'mila', 'noe'], 2, ['cuisine', 'repasser', 'aspirateur', 'vaisselle', 'table', 'arroser', 'chat', 'lit'],
        [pasPour('cuisine', ['mila', 'noe'], 'Cuisiner et repasser : pour les adultes.', 'Le four et les plaques brûlent : cuisiner, c’est pour un adulte.'), pasPour('repasser', ['mila', 'noe'], '', 'Le fer brûle : repasser, c’est pour un adulte.'),
          pasPour('aspirateur', ['noe'], 'L’aspirateur est trop lourd pour Noé.', 'L’aspirateur est trop lourd pour Noé.')], 'Tout est fait, personne n’en fait trop : bravo, la famille !'),
      function (rnd) {
        var a = un(['mila', 'noe'], rnd), b = a === 'mila' ? 'noe' : 'mila', n = 3 + Math.floor(rnd() * 2), tour = [], i;
        for (i = 0; i < n; i++) tour.push(i % 2 ? b : a);
        var bon = n % 2 ? b : a;
        return { t: 'choix', tuiles: true, txt: 'Mila et Noé mettent la table chacun leur tour. Regarde le tableau : à qui le tour ' + M.JOURS[n] + ' ?', savoir: 'Chacun son tour : c’est une manière simple de partager.',
          panneau: { p: 'tour', tour: tour }, options: ['mila', 'noe', 'papa'].map(function (q) { return q === bon ? { id: q, img: q, mot: M.NOMS[q], ok: true } : { id: q, img: q, mot: M.NOMS[q], aide: q === 'papa' ? 'Papa n’est pas dans ce tableau : c’est Mila et Noé, chacun leur tour.' : 'Regarde qui l’a fait la veille : ce n’est pas deux fois de suite le même.' }; }) };
      },
      service
    ] });

  /* ───────── 10. j'écris un petit mot ───────── */
  function phrase(txt, image, mots, pieges, autres, savoir) {
    return function (rnd) {
      var tuiles = mots.concat(pieges || []).map(function (m, i) { return { id: 'm' + i, mot: m }; }), bon = tuiles.slice(0, mots.length).map(function (t) { return t.id; });
      var ok = [bon].concat((autres || []).map(function (o) { return o.map(function (i) { return 'm' + i; }); }));
      var m = M.melange(tuiles, rnd), k = 0; while (m.slice(0, 2).map(function (t) { return t.id; }).join() === bon.slice(0, 2).join() && k++ < 9) m = M.melange(tuiles, rnd);
      return { t: 'phrase', txt: txt, savoir: savoir, panneau: image, tuiles: m, accepte: ok, modele: mots.join(' ') };
    };
  }
  M.MISSIONS[7].push({ id: 'mot', nom: 'J’écris un petit mot', ico: 'motDoux', teinte: '#fff6b3',
    retenir: 'un petit mot, une liste : écrire sert à dire merci, à prévenir et à ne rien oublier.',
    defi: 'Écris un vrai petit mot pour quelqu’un de ta famille, et cache-le là où il le trouvera.',
    manches: [
      phrase('Mamie a fait un gâteau. Écris-lui un mot : touche les étiquettes dans l’ordre, puis valide.', { p: 'duo', duo: ['mamie', 'gateau', 'mila'] }, ['Merci', 'Mamie', 'pour', 'le', 'gâteau !'], [], [], 'Une majuscule au début, un point d’exclamation à la fin : « Merci Mamie pour le gâteau ! »'),
      function (rnd) {
        var manque = [['lait', 'lait'], ['oeufs', 'œufs'], ['baguette', 'pain']], reste = [['pates', 'pâtes'], ['riz', 'riz'], ['confiture', 'confiture']];
        return { t: 'depose', forme: 'sac', direct: true, ecrit: true, txt: 'Le frigo est presque vide. Écris la liste : glisse sur la feuille seulement ce qui manque.', savoir: 'Sur la liste : ce qui manque, et rien d’autre. Maintenant, on n’oubliera rien.',
          panneau: { p: 'note', titre: 'Dans la cuisine', lignes: ['Il n’y a plus de lait.', 'Il n’y a plus d’œufs.', 'Il n’y a plus de pain.', 'Il reste des pâtes, du riz et de la confiture.'] }, zones: [zn('liste', 'La liste de courses')],
          pieces: M.melange(manque.map(function (x) { return { id: x[0], mot: x[1], z: 'liste' }; }).concat(reste.map(function (x) { return { id: x[0], mot: x[1], aide: 'Il reste encore ' + ({ riz: 'du ', confiture: 'de la ' }[x[0]] || 'des ') + x[1] + ' : pas besoin d’en racheter.' }; })), rnd) };
      },
      phrase('Papi emmène Mila jouer chez Lina. Elle laisse un mot pour prévenir Maman.', { p: 'note', titre: 'Ce qu’il faut dire', lignes: ['Où je suis : chez Lina.', 'Quand je rentre : à 5 heures.'] }, ['Je suis', 'chez Lina.', 'Je rentre', 'à 5 heures.'], ['demain.'], [[2, 3, 0, 1]], 'Dire où l’on est et quand on rentre : Maman est rassurée.'),
      function (rnd) {
        return { t: 'choix', txt: 'Mila a fini la boîte de céréales. Quel mot colle-t-elle sur le frigo ?', savoir: 'Un petit mot sur le frigo, et celui qui fait les courses est prévenu.', panneau: { p: 'image', img: 'cereales', mot: 'La boîte est vide' },
          options: M.melange([{ id: 'a', mot: 'Il n’y a plus de céréales.', ok: true }, { id: 'b', mot: 'J’aime beaucoup les céréales.', aide: 'C’est vrai, mais ce mot ne dit pas qu’il faut en racheter.' }, { id: 'c', mot: 'Les céréales sont dans le placard.', aide: 'Justement, il n’y en a plus ! Le mot doit le dire.' }], rnd) };
      },
      phrase('Maman part travailler très tôt. Écris-lui un mot doux pour sa journée.', { p: 'duo', duo: ['mila', 'coeur', 'maman'] }, ['Bonne', 'journée', 'Maman !', 'Je', 't’aime.'], ['Bonsoir'], [[3, 4, 0, 1, 2]], 'Un mot doux trouvé le matin, et toute la journée est plus belle.')
    ] });

  M.GRADES = { 4: ['Petit curieux', 'Apprenti débrouillard', 'Débrouillard', 'Presque grand', 'Grand de la maison'], 7: ['Apprenti', 'Débrouillard', 'Bras droit', 'Presque autonome', 'Grand de la maison'] };

  /* ───────── la logique partagée par le jeu et par verifier.js ───────── */
  // cette pièce peut-elle aller dans cette zone ? (mode direct)
  M.accepte = function (p, z) { return !!((p.z && p.z === z.id) || (p.g && p.g === z.g)); };
  function indexZone(d, id) { for (var i = 0; i < d.zones.length; i++) if (d.zones[i].id === id) return i; return -1; }
  // en mode « valider » : le premier souci d'un rangement { pièce: zone }, ou null si tout est juste
  M.verdict = function (d, place) {
    var i, r, f, regles = d.regles || [];
    function dans(z) { return d.pieces.filter(function (p) { return place[p.id] === z; }); }
    for (i = 0; i < regles.length; i++) {
      r = regles[i]; f = [];
      if (r.r === 'tous') { if (d.pieces.some(function (p) { return !place[p.id]; })) return { aide: r.aide, fautifs: [], regle: i }; }
      else if (r.r === 'bon') { d.pieces.forEach(function (p) { var z = place[p.id]; if (z ? !M.accepte(p, d.zones[indexZone(d, z)]) : !!(p.z || p.g)) f.push(p.id); }); }
      else if (r.r === 'dans') { if (place[r.p] && r.z.indexOf(place[r.p]) < 0) f.push(r.p); }
      else if (r.r === 'avant') { if (place[r.p] && indexZone(d, place[r.p]) >= indexZone(d, r.z)) f.push(r.p); }
      else if (r.r === 'pasDans') { if (place[r.p] && r.z.indexOf(place[r.p]) >= 0) f.push(r.p); }
      else if (r.r === 'fam') { var nb = dans(r.z).filter(function (p) { return p.fam === r.fam; }); if (nb.length < r.min) return { aide: r.aide, fautifs: [], regle: i }; if (nb.length > r.max) f = nb.slice(r.max).map(function (p) { return p.id; }); }
      else if (r.r === 'famMax') { d.zones.forEach(function (z) { var l = dans(z.id).filter(function (p) { return p.fam === r.fam; }); if (l.length > r.n) f = f.concat(l.slice(r.n).map(function (p) { return p.id; })); }); }
      else if (r.r === 'famPas') { f = dans(r.z).filter(function (p) { return p.fam === r.fam; }).map(function (p) { return p.id; }); }
      else if (r.r === 'chacun') { if (d.zones.some(function (z) { var k = dans(z.id).length; return k < r.min || k > r.max; })) return { aide: r.aide, fautifs: [], regle: i }; }
      else if (r.r === 'total') { if (dans(r.z).reduce(function (s, p) { return s + p.prix; }, 0) !== r.val) return { aide: r.aide, fautifs: [], regle: i }; }
      if (f.length) return { aide: r.aide, fautifs: f, regle: i };
    }
    return null;
  };
  // une solution : en mode direct, la suite des poses ; en mode valider, un rangement complet trouvé par essais
  M.resoudre = function (d) {
    var place = {}, compte = {}, i;
    if (d.direct) {
      var poses = [], faits = {}, reste = d.pieces.filter(function (p) { return p.z || p.g; }), bouge = true;
      d.zones.forEach(function (z) { compte[z.id] = 0; });
      Object.keys(d.base || {}).forEach(function (b) { faits[b] = 1; });
      while (bouge) {
        bouge = false;
        for (i = 0; i < reste.length; i++) {
          var p = reste[i];
          if ((p.apres || []).some(function (a) { return !faits[a] && d.pieces.some(function (q) { return q.id === a; }); })) continue;
          var z = d.zones.filter(function (zz) { return M.accepte(p, zz) && (!zz.cap || compte[zz.id] < zz.cap); })[0];
          if (!z) continue;
          compte[z.id]++; faits[p.id] = 1; poses.push([p.id, z.id]); reste.splice(i, 1); bouge = true; break;
        }
      }
      var fini = d.fin === 'zones' ? d.zones.every(function (zz) { return compte[zz.id] >= zz.cap; }) : reste.length === 0;
      return fini ? poses : null;
    }
    var tous = (d.regles || []).some(function (r) { return r.r === 'tous'; }), trouve = null;
    d.zones.forEach(function (z) { compte[z.id] = 0; });
    (function essai(k) {
      if (trouve) return;
      if (k === d.pieces.length) { if (!M.verdict(d, place)) trouve = Object.assign({}, place); return; }
      var p = d.pieces[k], j, z;
      for (j = 0; j < d.zones.length && !trouve; j++) { z = d.zones[j]; if (z.cap && compte[z.id] >= z.cap) continue; place[p.id] = z.id; compte[z.id]++; essai(k + 1); compte[z.id]--; }
      if (!tous && !trouve) { place[p.id] = null; essai(k + 1); }
      delete place[p.id];
    })(0);
    return trouve;
  };

  // la typographie française, une fois pour toutes : apostrophes courbes, espaces insécables avant ! ? : ; et dans les guillemets
  function typo(s) { return s.replace(/'/g, '’').replace(/ ([!?:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  var TEXTES = { txt: 1, savoir: 1, aide: 1, mot: 1, dit: 1, avant: 1, peu: 1, trop: 1, retenir: 1, defi: 1, nom: 1, titre: 1, modele: 1, objet: 1, quand: 1 };
  function soigne(o) {
    if (!o || typeof o !== 'object') return o;
    if (Array.isArray(o)) { o.forEach(function (x, i) { if (typeof x === 'string') o[i] = x; else soigne(x); }); return o; }
    Object.keys(o).forEach(function (k) { if (typeof o[k] === 'string') { if (TEXTES[k]) o[k] = typo(o[k]); } else if (k === 'lignes') o[k] = o[k].map(typo); else soigne(o[k]); });
    return o;
  }
  M.typo = typo;
  [4, 7].forEach(function (a) { M.MISSIONS[a].forEach(function (m) { m.nom = typo(m.nom); m.retenir = typo(m.retenir); m.defi = typo(m.defi); m.manches.forEach(function (x) { if (typeof x !== 'function') soigne(x); }); }); });
  [M.SYMBOLES, M.NOMS].forEach(function (o) { Object.keys(o).forEach(function (k) { o[k] = typo(o[k]); }); });
  M.concret = function (manche, rnd) { return typeof manche === 'function' ? soigne(manche(rnd)) : manche; };

  if (typeof module !== 'undefined' && module.exports) module.exports = M; else window.Maison = M;
})();
