// L'atelier des artistes : les missions des deux âges. Chaque mission est une suite d'étapes ; le moteur (jeu.js) sait
// jouer chaque type d'étape. serie(age, n) renvoie les huit missions de la série n : la première est toujours la même,
// les suivantes changent de tableaux, de couleurs et de modèles.
(function (racine) {
  'use strict';
  function hasard(g) { var s = (g * 2654435761 >>> 0) || 7; return function () { s ^= s << 13; s >>>= 0; s ^= s >>> 17; s ^= s << 5; s >>>= 0; return s / 4294967296; }; }
  function melange(t, r) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = Math.floor(r() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }

  var CHAUD = ['rouge', 'orange', 'jaune'], FROID = ['bleu', 'vert', 'violet'];
  var TAMPONS = [['etoile', 'jaune'], ['coeur', 'rouge'], ['feuille', 'vert'], ['rond', 'bleu'], ['fleur', 'rose'], ['lune', 'violet']];
  var DETAILS = { jardin: [1, 2, 4, 0, 3, 5], mer: [1, 3, 0, 2, 4, 5], nuit: [1, 2, 0, 3, 5, 4] };

  // ---------- 4 ans ----------
  function frise(motif, long, r) {
    var ligne = [], i, autres;
    for (i = 0; i < long; i++) ligne.push(motif[i % motif.length]);
    autres = melange(TAMPONS.map(function (_, k) { return k; }).filter(function (k) { return motif.indexOf(k) < 0; }), r);
    return { type: 'frise', ligne: ligne, trous: 2, choix: melange(motif.filter(function (k, j) { return motif.indexOf(k) === j; }).concat(autres).slice(0, 3), r) };
  }
  function quatre(n) {
    var r = hasard(n * 31 + 4), scene = ['jardin', 'mer', 'nuit'][n % 3], dt = DETAILS[scene], dec = n % 2 * 3, tp = melange([0, 1, 2, 3, 4, 5], r);
    var teintes = melange([[210, 'bleu'], [0, 'rouge'], [130, 'vert'], [280, 'violet'], [30, 'orange']], n ? r : function () { return 0.99; });
    var modeles = [['bonhomme', 'chat'], ['tortue', 'bonhomme'], ['chat', 'tortue']][n % 3];
    var pots = melange(['rouge', 'jaune', 'bleu', 'vert', 'orange', 'violet', 'rose'], r).slice(0, 4);
    if (!n) { tp = [0, 1, 2, 3, 4, 5]; pots = ['rouge', 'jaune', 'bleu', 'vert']; }
    var objets = melange(CHAUD.map(function (c) { return { tache: c, bac: 'chaud' }; }).concat(FROID.map(function (c) { return { tache: c, bac: 'froid' }; })), r);
    if (!n) objets = ['rouge', 'bleu', 'jaune', 'vert', 'orange', 'violet'].map(function (c) { return { tache: c, bac: CHAUD.indexOf(c) >= 0 ? 'chaud' : 'froid' }; });
    return [
      { id: 'points', titre: 'Petits points', icone: 'points', chute: 'Avec des points et des petits traits, tu as peint un arbre entier !', etapes: [
        { type: 'peindre', decor: 'arbre', outils: ['points'], couleurs: ['rouge', 'orange', 'jaune', 'vert', 'vertclair'], taille: 2, buts: [{ zone: 'feuillage', outil: 'points', n: 14, picto: 'points' }],
          dit: 'Peins les feuilles de l’arbre avec plein de petits points. Choisis une couleur, puis tape, tape, tape !', aide: 'Tape dans le grand rond blanc, tout autour des branches.' },
        { type: 'peindre', garde: true, decor: 'arbre', guide: 'herbe', outils: ['traits', 'points'], couleurs: ['vert', 'vertclair', 'jaune', 'rouge', 'orange'], taille: 1, buts: [{ zone: 'herbe', outil: 'traits', n: 12, picto: 'traits' }],
          dit: 'Et maintenant, l’herbe ! Fais glisser ton doigt tout en bas : les petits traits poussent comme des brins d’herbe.', aide: 'Fais glisser ton doigt en bas de la feuille, dans l’herbe.', expose: 'Mon arbre en petits points' }] },
      { id: 'chaud', titre: 'Chaud ou froid ?', icone: 'chaud', chute: 'Rouge, orange, jaune : les couleurs chaudes. Bleu, vert, violet : les couleurs froides.', etapes: [
        { type: 'tri', bacs: [{ id: 'chaud', n: 'chaud', picto: 'soleil' }, { id: 'froid', n: 'froid', picto: 'flocon' }], objets: objets,
          dit: 'Rouge, orange, jaune : les couleurs chaudes vont avec le soleil. Bleu, vert, violet : les couleurs froides vont avec le flocon. Où va cette couleur ?',
          aides: { chaud: 'C’est une couleur chaude, comme le feu. Elle va avec le soleil.', froid: 'C’est une couleur froide, comme la glace. Elle va avec le flocon.' } }] },
      { id: 'detail', titre: 'Le détail caché', icone: 'loupe', chute: 'Quel œil de peintre ! Tu as tout retrouvé.', etapes: [0, 1, 2].map(function (k) {
        return { type: 'toucher', scene: scene, detail: dt[(k + dec) % 6], dit: k ? 'Encore un ! Regarde bien dans la loupe, puis touche-le dans le tableau.' : 'Regarde dans la loupe : c’est un petit bout du tableau. Où est-il ? Touche-le !', aide: 'Regarde les couleurs dans la loupe, et cherche les mêmes dans le tableau.' };
      }) },
      { id: 'clair', titre: 'Clair ou foncé ?', icone: 'nuances', chute: 'Du plus clair au plus foncé : c’est un dégradé.', etapes: [
        { type: 'nuances', mode: 'clair', teinte: teintes[0][0], nom: teintes[0][1], n: 3, ordre: melange([0, 1, 2], r), dit: 'Voici trois pots de ' + teintes[0][1] + '. Touche le plus clair !', aide: 'Le plus clair, c’est celui qui a le plus de blanc.' },
        { type: 'nuances', mode: 'fonce', teinte: teintes[1][0], nom: teintes[1][1], n: 3, ordre: melange([0, 1, 2], r), dit: 'Et maintenant, touche le pot le plus foncé !', aide: 'Le plus foncé, c’est le plus sombre, comme la nuit.' },
        { type: 'nuances', mode: 'ordre', teinte: teintes[2][0], nom: teintes[2][1], n: 4, ordre: melange([0, 1, 2, 3], r), dit: 'Range les pots sur l’étagère : touche d’abord le plus clair, puis un peu plus foncé, jusqu’au plus foncé.', aide: 'Cherche le plus clair parmi ceux qui restent.' }] },
      { id: 'papillon', titre: 'Le papillon', icone: 'papillon', chute: 'Les deux ailes sont pareilles, comme dans un miroir : c’est la symétrie.', etapes: [
        { type: 'symetrie', motif: [pots[0], pots[1], pots[2], pots[3]], pots: melange(pots, r), dit: 'Les deux ailes du papillon sont pareilles. Colorie l’aile blanche comme l’autre : choisis un pot, puis touche l’aile.', aide: 'Regarde la couleur qui clignote sur l’autre aile. Prends le même pot !' },
        { type: 'peindre', decor: 'papillon', miroir: true, outils: ['pinceau', 'points', 'tampon'], formes: ['rond', 'coeur', 'etoile', 'fleur'], couleurs: ['rouge', 'orange', 'jaune', 'vert', 'bleuciel', 'violet', 'rose'], taille: 1, buts: [{ n: 6, picto: 'pinceau' }],
          dit: 'À toi de décorer ton papillon ! Peins sur une aile : par magie, l’autre aile fait pareil.', aide: 'Peins sur une aile du papillon.', expose: 'Mon papillon' }] },
      { id: 'frise', titre: 'La frise', icone: 'frise', chute: 'Un motif qui se répète, encore et encore : c’est une frise.', etapes: [
        frise([tp[0], tp[1]], 6, r), frise([tp[2], tp[3], tp[4]], 8, r), frise([tp[5], tp[0], tp[0]], 8, r)].map(function (f, k) {
        f.dit = k ? 'Encore une frise ! Quel tampon vient après ?' : 'La frise se répète. Quel tampon vient après ? Touche-le pour tamponner.'; f.aide = 'Regarde : le même petit groupe revient toujours.'; return f;
      }) },
      { id: 'modeler', titre: 'La pâte à modeler', icone: 'modeler', chute: 'Des boules, des boudins, des galettes : avec des formes simples, on peut tout modeler.', etapes: modeles.map(function (m, k) {
        return { type: 'poser', modele: m, dit: k ? 'Un autre modelage ! Pose chaque morceau à sa place.' : 'Voici des morceaux de pâte à modeler. Fais glisser chaque morceau à sa place.', aide: 'Regarde la forme en pointillés : quel morceau a la même forme ?' };
      }) },
      { id: 'collage', titre: 'Les papiers découpés', icone: 'papier', chute: 'Tu as fait un collage, comme les grands artistes !', etapes: [
        { type: 'peindre', decor: '', fonds: ['creme', 'ciel', 'nuit', 'rose'], outils: ['papier', 'tampon'], formes: ['etoile', 'coeur', 'fleur', 'rond'], couleurs: ['rouge', 'orange', 'jaune', 'vert', 'bleuciel', 'bleu', 'violet', 'rose', 'blanc', 'noir'], taille: 1, buts: [{ outil: 'papier', n: 5, picto: 'papier' }],
          dit: 'Voici des papiers de toutes les couleurs, déjà découpés. Choisis une forme et une couleur, puis colle-les sur ta feuille !', aide: 'Choisis une forme de papier, puis touche la feuille pour la coller.', expose: 'Mon collage' }] }
    ];
  }

  // ---------- 7 ans ----------
  function sept(n) {
    var r = hasard(n * 53 + 7), i, styles = ['pointillisme', 'impressionnisme', 'decoupes', 'geometrique'], sujets = ['arbre', 'bateau', 'maison', 'fleurs'];
    var tirage = melange(styles, r).concat([styles[Math.floor(r() * 4)]]), suj = melange(sujets, r).concat([sujets[Math.floor(r() * 4)]]);
    if (!n) { tirage = ['pointillisme', 'decoupes', 'impressionnisme', 'geometrique', 'pointillisme']; suj = ['arbre', 'bateau', 'maison', 'fleurs', 'bateau']; }
    var lampes = n ? melange([[-1, -0.6], [1, -0.6], [0, -1]], r) : [[-1, -0.6], [1, -0.6], [0, -1]];
    var tableaux = n ? melange(['dame', 'lac', 'fruits', 'garcon', 'champs', 'vase'], r) : ['lac', 'dame', 'fruits', 'champs', 'vase', 'garcon'];
    var quiz = [];
    for (i = 0; i < 5; i++) quiz.push({ type: 'style', style: tirage[i], sujet: suj[i], graine: n * 10 + i + 1, dit: i ? 'Et ce tableau-là ?' : 'De quelle manière ce tableau est-il peint ? Observe bien les touches de peinture.' });
    return [
      { id: 'pointillisme', titre: 'Le pointillisme', icone: 'points', chute: 'Vu de loin, le jaune et le bleu deviennent du vert : c’est ton œil qui mélange les points.', etapes: [
        { type: 'savoir', style: 'pointillisme', sujet: 'bateau', titre: 'Le pointillisme',
          texte: 'Vers 1885, en France, les peintres Georges Seurat et Paul Signac posent sur la toile des milliers de petits points de couleurs pures, côte à côte, sans les mélanger. Quand on recule, l’œil les mélange tout seul !',
          dit: 'Lis la fiche, puis à toi de jouer.' },
        { type: 'peindre', decor: 'colline', outils: ['points'], couleurs: ['jaune', 'bleuciel', 'rouge'], taille: 1, recule: true,
          buts: [{ zone: 'pre', outil: 'points', couleurs: ['jaune', 'bleuciel'], n: 14, nom: 'Le pré, en jaune et en bleu' }, { zone: 'ciel', outil: 'points', couleurs: ['rouge', 'jaune'], n: 14, nom: 'Le ciel, en rouge et en jaune' }],
          dit: 'Pas de vert ni d’orange sur ta palette ! Peins le pré avec des points jaunes et des points bleus, et le ciel du soir avec des points rouges et jaunes. Puis recule avec le bouton en forme d’œil.',
          aide: 'Il faut des points des deux couleurs dans chaque partie du tableau.', expose: 'Soir sur la colline' }] },
      { id: 'decoupes', titre: 'Les papiers découpés', icone: 'papier', chute: 'Découper directement dans la couleur : une idée toute simple, et il fallait y penser !', etapes: [
        { type: 'savoir', style: 'decoupes', sujet: 'fleurs', titre: 'Les papiers découpés',
          texte: 'À la fin de sa vie, dans les années 1940, le peintre Henri Matisse ne peut plus rester debout devant sa toile. Alors il découpe des formes dans des papiers peints à la gouache, et les fait épingler au mur. Il appelle cela « dessiner avec des ciseaux ».',
          dit: 'Lis la fiche, puis à toi de jouer.' },
        { type: 'peindre', decor: '', fonds: ['creme', 'ciel', 'nuit', 'rose'], outils: ['papier', 'tampon'], formes: ['etoile', 'coeur', 'feuille', 'rond', 'fleur', 'lune'], couleurs: ['rouge', 'orange', 'jaune', 'vert', 'bleuciel', 'bleu', 'violet', 'rose', 'blanc', 'noir'], taille: 1,
          buts: [{ outil: 'papier', n: 6, nom: 'Six papiers collés' }, { outil: 'papier', varie: 3, nom: 'Trois couleurs au moins' }],
          dit: 'Compose ton tableau avec des papiers découpés : au moins six papiers, de trois couleurs différentes. Fais-les se chevaucher !', aide: 'Choisis une forme, une couleur, puis touche la feuille. Tu peux faire glisser le papier avant de le lâcher.', expose: 'Mes papiers découpés' }] },
      { id: 'geometrie', titre: 'L’abstraction géométrique', icone: 'grille', chute: 'Dans un tableau abstrait, on ne reconnaît ni objet ni personne : il joue avec les lignes et les couleurs.', etapes: [
        { type: 'savoir', style: 'geometrique', sujet: 'arbre', titre: 'L’abstraction géométrique',
          texte: 'Vers 1920, le peintre néerlandais Piet Mondrian ne garde que l’essentiel : des lignes noires bien droites, du blanc, et les trois couleurs primaires, le rouge, le jaune et le bleu. Son tableau ne représente ni un arbre ni une maison : il est abstrait.',
          dit: 'Lis la fiche, puis à toi de jouer.' },
        { type: 'mondrian', grille: n % 3, dit: 'Compose ton tableau abstrait. La règle : seulement du rouge, du jaune et du bleu, les trois ensemble, du blanc qui reste, et jamais deux voisins de la même couleur.', aide: 'Vérifie les trois règles écrites à côté du tableau.', expose: 'Composition en rouge, jaune et bleu' }] },
      { id: 'genres', titre: 'Portrait, paysage, nature morte', icone: 'genres', chute: 'Une nature morte montre des objets qui ne bougent pas : fruits, fleurs, vaisselle…', etapes: [
        { type: 'tri', bacs: [{ id: 'portrait', n: 'Portrait', picto: 'portrait' }, { id: 'paysage', n: 'Paysage', picto: 'paysage' }, { id: 'nature morte', n: 'Nature morte', picto: 'nature' }], objets: tableaux.map(function (t) { return { tableau: t }; }),
          dit: 'Un portrait montre une personne. Un paysage montre la nature ou une ville, vue de loin. Une nature morte montre des objets posés. Range chaque tableau !',
          aides: { portrait: 'On voit le visage d’une personne : c’est un portrait.', paysage: 'On voit la nature, de loin : c’est un paysage.', 'nature morte': 'Ce sont des objets posés sur une table : c’est une nature morte.' } },
        { type: 'poser', regle: 'table', dit: 'Compose ta nature morte : pose les quatre objets sur la table. Un objet posé plus bas paraît plus près : fais-en passer un devant un autre.', aide: 'Les objets se posent sur la table marron. Deux objets doivent se chevaucher.' }] },
      { id: 'paysage', titre: 'Près et loin', icone: 'perspective', chute: 'Plus une chose est loin, plus on la dessine petite, et plus haut vers l’horizon.', etapes: [
        { type: 'toucher', scene: 'plage', zone: 'horizon', dit: 'Dans un paysage, la ligne d’horizon est la ligne où le ciel touche la mer ou la terre. Touche la ligne d’horizon.', aide: 'Cherche la ligne où la mer s’arrête et où le ciel commence.' },
        { type: 'toucher', scene: 'plage', zone: 'premier', dit: 'Le premier plan, c’est ce qui est tout près de nous, en bas du tableau, dessiné en grand. Touche le premier plan.', aide: 'Le parasol, le seau et le crabe sont tout près : ils sont en bas, et grands.' },
        { type: 'toucher', scene: 'plage', zone: 'arriere', dit: 'L’arrière-plan, c’est ce qui est très loin, dessiné tout petit, près de l’horizon. Touche l’arrière-plan.', aide: 'L’île et le voilier sont très loin : ils sont tout petits, près de l’horizon.' },
        { type: 'poser', perspective: n % 2 ? 'mouton' : 'arbre', dit: n % 2 ? 'Trois moutons broutent au bord du chemin. Pose chacun sur une croix : près, c’est grand ; loin, c’est petit.' : 'Trois arbres poussent au bord du chemin. Pose chacun sur une croix : près, c’est grand ; loin, c’est petit.', aide: 'Le plus grand va tout près de nous, en bas. Le plus petit va tout au fond, près de l’horizon.' },
        { type: 'poser', perspective: n % 2 ? 'arbre' : 'mouton', cote: -1, dit: 'Même chose de l’autre côté du chemin, sans te tromper !', aide: 'Le plus grand va tout près de nous, en bas. Le plus petit va tout au fond, près de l’horizon.' }] },
      { id: 'lumiere', titre: 'Ombre et lumière', icone: 'lumiere', chute: 'Clair du côté de la lumière, foncé de l’autre côté : voilà comment un rond devient une boule.', etapes: [
        { type: 'lumiere', mode: 'explorer', dit: 'Fais glisser la lampe d’un côté à l’autre, et regarde la boule : où est-elle claire ? Où est son ombre ?', aide: 'Déplace la lampe tout à gauche, puis tout à droite.' },
        { type: 'lumiere', mode: 'eclaire', lampe: lampes[0], dit: 'La lampe ne bouge plus. Laquelle de ces trois boules est éclairée comme il faut ?', aide: 'Le côté clair de la boule regarde toujours la lampe.' },
        { type: 'lumiere', mode: 'ombre', lampe: lampes[1], dit: 'Où tombe l’ombre de la boule ? Touche le bon endroit.', aide: 'L’ombre tombe toujours du côté opposé à la lampe.' },
        { type: 'lumiere', mode: 'touche', lampe: lampes[n % 2 ? 1 : 0], dit: 'Ce rond est tout plat. Pose une touche de peinture claire au bon endroit pour en faire une boule.', aide: 'La touche claire se pose du côté de la lampe.' }] },
      { id: 'portrait', titre: 'Le portrait', icone: 'visage', chute: 'Les yeux au milieu de la tête : c’est le secret des portraitistes. Vérifie dans un miroir !', etapes: [
        { type: 'poser', visage: 'guide', dit: 'On croit souvent que les yeux sont en haut de la tête. Erreur : ils sont juste au milieu ! Pose chaque morceau du visage sur les repères.', aide: 'Suis les lignes : les yeux sur la ligne rouge, le bas du nez sur la ligne bleue.' },
        { type: 'poser', visage: 'libre', dit: 'Les repères ont disparu. Refais le visage de mémoire : les yeux à la moitié, le nez à mi-chemin du menton, la bouche juste dessous.', aide: 'Les yeux sont à la moitié de la tête ; les oreilles entre les yeux et le bas du nez.' }] },
      { id: 'styles', titre: 'À la manière de…', icone: 'styles', chute: 'Te voilà capable de reconnaître quatre grandes manières de peindre.', etapes: [
        { type: 'savoir', style: 'impressionnisme', sujet: 'arbre', titre: 'L’impressionnisme',
          texte: 'Dans les années 1870, Claude Monet et ses amis sortent peindre dehors. La lumière change vite : ils peignent par touches rapides, que l’on voit sur la toile. On les appelle les impressionnistes. Tu connais maintenant quatre manières de peindre : sauras-tu les reconnaître ?',
          dit: 'Lis la fiche, puis à toi de jouer.' }].concat(quiz) }
    ];
  }

  var D = {
    tampons: TAMPONS, chaud: CHAUD, froid: FROID,
    serie: function (age, n) { return String(age) === '4' ? quatre(n || 0) : sept(n || 0); },
    nombre: 8
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.ARTISTES_DONNEES = D;
})(typeof window !== 'undefined' ? window : this);
