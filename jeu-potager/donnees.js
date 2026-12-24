/* Le potager des saisons : ce qu'on y cultive, ce qu'on en dit, et les missions de chaque âge.
 * Les faits sont volontairement simples et sûrs. Quand la nature est nuancée, la phrase le dit : la tomate est un fruit
 * pour le botaniste et un légume à la cuisine ; les « gourmands » du jardin nourrissent aussi ses amis.
 * Les dates sont celles d'un potager de France, au climat tempéré : elles varient un peu d'une région à l'autre.
 * node verifier.js contrôle ce fichier. */
(function (racine) {
  'use strict';

  var SAISONS = [
    { id: 'printemps', nom: 'Printemps', le: 'le printemps', du: 'du printemps' },
    { id: 'ete', nom: 'Été', le: 'l’été', du: 'de l’été' },
    { id: 'automne', nom: 'Automne', le: 'l’automne', du: 'de l’automne' },
    { id: 'hiver', nom: 'Hiver', le: 'l’hiver', du: 'de l’hiver' }
  ];
  var MOIS = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
  var SAISON_DU_MOIS = ['hiver', 'hiver', 'printemps', 'printemps', 'printemps', 'ete', 'ete', 'ete', 'automne', 'automne', 'automne', 'hiver'];

  // nom : sur l'étiquette ; le : dans une phrase. Sert aux paniers de tri, aux réponses et aux fiches.
  var NOMS = {
    carotte: ['Carotte', 'la carotte'], radis: ['Radis', 'le radis'], pommeDeTerre: ['Pomme de terre', 'la pomme de terre'], oignon: ['Oignon', 'l’oignon'],
    poireau: ['Poireau', 'le poireau'], salade: ['Salade', 'la salade'], mache: ['Mâche', 'la mâche'], epinard: ['Épinard', 'l’épinard'], courgette: ['Courgette', 'la courgette'],
    citrouille: ['Citrouille', 'la citrouille'], fraise: ['Fraise', 'la fraise'], pomme: ['Pomme', 'la pomme'], poire: ['Poire', 'la poire'], cerise: ['Cerises', 'les cerises'],
    tomate: ['Tomate', 'la tomate'], haricot: ['Haricot vert', 'le haricot vert'], petitPois: ['Petits pois', 'les petits pois'], mais: ['Maïs', 'le maïs'],
    chouFleur: ['Chou-fleur', 'le chou-fleur'], artichaut: ['Artichaut', 'l’artichaut'], asperge: ['Asperge', 'l’asperge'], betterave: ['Betterave', 'la betterave'], ail: ['Ail', 'l’ail'],
    tournesol: ['Tournesol', 'le tournesol'], tulipe: ['Tulipe', 'la tulipe'],
    coccinelle: ['Coccinelle', 'la coccinelle'], abeille: ['Abeille', 'l’abeille'], verDeTerre: ['Ver de terre', 'le ver de terre'], herisson: ['Hérisson', 'le hérisson'],
    mesange: ['Mésange', 'la mésange'], crapaud: ['Crapaud', 'le crapaud'], puceron: ['Puceron', 'le puceron'], limace: ['Limace', 'la limace'], escargot: ['Escargot', 'l’escargot'], chenille: ['Chenille', 'la chenille'],
    epluchures: ['Épluchures', 'les épluchures'], trognon: ['Trognon de pomme', 'le trognon de pomme'], feuillesMortes: ['Feuilles mortes', 'les feuilles mortes'], marcCafe: ['Marc de café', 'le marc de café'],
    coquilleOeuf: ['Coquilles d’œuf', 'les coquilles d’œuf'], bouteille: ['Bouteille en plastique', 'la bouteille en plastique'], canette: ['Canette', 'la canette'], pile: ['Pile', 'la pile']
  };

  // Ce qu'on range dans son panier à la fin d'une mission : un dessin, un nom, deux phrases.
  var RECOLTES = {
    radis: { nom: 'Radis', faits: ['Le radis pousse très vite : en un mois, il est prêt.', 'On mange sa racine, ronde et rose, qui grossit sous la terre.'] },
    haricot: { nom: 'Haricot', faits: ['La graine de haricot germe en quelques jours si elle a de l’eau et de la chaleur.', 'Ses fleurs deviennent des gousses, pleines de nouvelles graines.'] },
    coccinelle: { nom: 'Coccinelle', faits: ['La coccinelle mange les pucerons qui abîment les plantes.', 'L’hiver, elle dort à l’abri, sous une écorce ou des feuilles mortes.'] },
    tomate: { nom: 'Tomate', faits: ['La tomate aime la chaleur : elle mûrit en été.', 'Elle naît d’une fleur jaune. D’abord verte, elle rougit au soleil.'] },
    fraise: { nom: 'Fraise', faits: ['Le fraisier pousse au ras du sol.', 'Sa fleur blanche devient une fraise à la fin du printemps.'] },
    herisson: { nom: 'Hérisson', faits: ['La nuit, le hérisson mange des limaces et des insectes.', 'Un tas de feuilles au fond du jardin lui fait un bon abri pour l’hiver.'] },
    citrouille: { nom: 'Citrouille', faits: ['La citrouille a besoin de beaucoup de place : ses tiges courent sur le sol.', 'On la sème au printemps et on la récolte en automne.'] },
    poireau: { nom: 'Poireau', faits: ['Le poireau ne craint pas le froid : on le récolte en automne et en hiver.', 'On mange le bas de ses longues feuilles, blanc et tendre.'] },
    tournesol: { nom: 'Tournesol', faits: ['Jeune, le tournesol suit le soleil du matin au soir.', 'Sa grande fleur donne des centaines de graines, que les oiseaux adorent.'] },
    tulipe: { nom: 'Tulipe', faits: ['La tulipe pousse à partir d’un bulbe, plein de réserves.', 'On plante le bulbe en automne. Il passe l’hiver sous la terre et fleurit au printemps.'] },
    poire: { nom: 'Poire', faits: ['La poire pousse sur un arbre : le poirier.', 'Au printemps, le poirier est couvert de fleurs blanches.'] },
    pomme: { nom: 'Pomme', faits: ['Chaque pomme vient d’une fleur du pommier.', 'Au cœur de la pomme, les pépins sont des graines.'] },
    abeille: { nom: 'Abeille', faits: ['En butinant, l’abeille transporte le pollen d’une fleur à l’autre.', 'Sans elle, beaucoup de fleurs ne donneraient pas de fruits.'] },
    petitPois: { nom: 'Petits pois', faits: ['Les petits pois sont des graines, rangées dans une gousse.', 'Ils aiment la fraîcheur : on les sème à la fin de l’hiver ou au début du printemps.'] },
    courgette: { nom: 'Courgette', faits: ['Le pied de courgette porte deux sortes de fleurs : des fleurs mâles et des fleurs femelles.', 'Seules les fleurs femelles, une fois pollinisées, donnent des courgettes.'] },
    carotte: { nom: 'Carotte', faits: ['La carotte est une racine : la plante y garde ses réserves.', 'Si on la laisse en terre, elle fleurit l’année suivante et fait des graines.'] },
    verDeTerre: { nom: 'Ver de terre', faits: ['Le ver de terre creuse des galeries : l’air et l’eau entrent dans le sol.', 'Il mange les feuilles mortes et les transforme en bonne terre.'] },
    pommeDeTerre: { nom: 'Pomme de terre', faits: ['La pomme de terre est un tubercule : une tige souterraine gonflée de réserves.', 'Si on en plante une, elle donne une nouvelle plante… et beaucoup de pommes de terre.'] }
  };

  /* ───────── les paniers où l'on trie ───────── */
  var BACS = {
    lieux: [{ id: 'sousTerre', nom: 'Sous la terre' }, { id: 'surTerre', nom: 'Sur la terre' }, { id: 'arbre', nom: 'Dans un arbre' }],
    cuisine: [{ id: 'coupe', nom: 'Fruits' }, { id: 'cagette', nom: 'Légumes' }],
    parties: [{ id: 'racine', nom: 'Racine' }, { id: 'tige', nom: 'Tige' }, { id: 'feuille', nom: 'Feuille' }, { id: 'fleur', nom: 'Fleur' }, { id: 'fruit', nom: 'Fruit' }, { id: 'graines', nom: 'Graine' }],
    betes: [{ id: 'ami', nom: 'Aide le jardin' }, { id: 'gourmand', nom: 'Grignote les plantes' }],
    compost: [{ id: 'bacCompost', nom: 'Au compost' }, { id: 'poubelle', nom: 'Pas au compost' }]
  };
  // Les six parties d'une plante, pour la planche à compléter. x, y : l'endroit à toucher sur le dessin (cadre 200 × 260).
  var PARTIES = [
    { id: 'racine', nom: 'la racine', x: 40, y: 230, role: 'Les racines tiennent la plante dans la terre et y boivent l’eau.' },
    { id: 'tige', nom: 'la tige', x: 46, y: 164, role: 'La tige porte les feuilles et conduit l’eau jusqu’en haut.' },
    { id: 'feuille', nom: 'la feuille', x: 34, y: 92, role: 'Les feuilles captent la lumière : c’est là que la plante fabrique sa nourriture.' },
    { id: 'fleur', nom: 'la fleur', x: 150, y: 40, role: 'La fleur attire les insectes. Une fois pollinisée, elle devient un fruit.' },
    { id: 'fruit', nom: 'le fruit', x: 174, y: 104, role: 'Le fruit grossit à la place de la fleur. Il protège les graines.' },
    { id: 'graines', nom: 'la graine', x: 172, y: 176, role: 'Chaque graine contient une future plante, prête à germer.' }
  ];

  /* ───────── les cultures du calendrier : mois où l'on peut semer (ou planter), et temps avant la récolte ───────── */
  var CULTURES = {
    radis: { les: 'les radis', ils: 'Ils', semis: [2, 3, 4, 5, 6, 7, 8], duree: 1 },
    petitPois: { les: 'les petits pois', ils: 'Ils', semis: [1, 2, 3], duree: 3 },
    carotte: { les: 'les carottes', ils: 'Elles', semis: [2, 3, 4, 5], duree: 4 },
    citrouille: { les: 'les citrouilles', ils: 'Elles', semis: [3, 4], duree: 5 },
    ail: { les: 'l’ail', ils: 'Il', semis: [9, 10], duree: 8, verbe: 'plante', planter: true },
    mache: { les: 'la mâche', ils: 'Elle', semis: [7, 8, 9], duree: 2 },
    poireau: { les: 'les poireaux', ils: 'Ils', semis: [2, 3], duree: 7 },
    tomate: { les: 'les tomates', ils: 'Elles', semis: [2, 3], duree: 4, abri: true },
    pommeDeTerre: { les: 'les pommes de terre', ils: 'Elles', semis: [3, 4], duree: 4, verbe: 'plante', planter: true }
  };
  function moisCible(q) { var d = CULTURES[q.plante].duree; return q.sens === 'semis' ? (q.mois - d + 12) % 12 : (q.mois + d) % 12; }
  function moisDepart(q) { return q.sens === 'semis' ? moisCible(q) : q.mois; }       // le mois où la graine est en terre
  function texteCalendrier(q) {
    var c = CULTURES[q.plante], d = c.duree, sing = c.ils === 'Il' || c.ils === 'Elle', met = sing ? 'met ' : 'mettent ', pron = /^l[’a]/.test(c.les) && sing ? (c.les === 'l’ail' ? 'le ' : 'la ') : 'les ';
    if (q.sens === 'semis') return 'Je veux récolter ' + c.les + ' en ' + MOIS[q.mois] + '. ' + c.ils + ' ' + met + d + ' mois à pousser. Quel mois dois-je ' + pron + (c.planter ? 'planter' : 'semer') + (c.abri ? ', bien au chaud dans la maison' : '') + ' ?';
    return 'Je ' + (c.verbe || 'sème') + ' ' + c.les + ' en ' + MOIS[q.mois] + (c.abri ? ', bien au chaud dans la maison' : '') + '. ' + c.ils + ' ' + met + d + ' mois à pousser. Quel mois vais-je ' + pron + 'récolter ?';
  }
  function aideCalendrier(q, n) {
    var d = CULTURES[q.plante].duree;
    if (q.sens === 'semis') return n < 2 ? 'Pars de ' + MOIS[q.mois] + ' et recule de ' + d + ' mois.' : 'Regarde la coccinelle : elle recule de ' + d + ' mois. Touche le mois où elle s’arrête.';
    return n < 2 ? 'Pars de ' + MOIS[q.mois] + ' et avance de ' + d + ' mois.' : 'Regarde la coccinelle : elle avance de ' + d + ' mois. Touche le mois où elle s’arrête.';
  }

  /* ───────── les expériences : on ne change qu'une seule chose ───────── */
  var FACTEURS = { eau: { nom: 'l’eau', avec: 'arrosée', sans: 'sans eau' }, lumiere: { nom: 'la lumière', avec: 'à la lumière', sans: 'dans le noir' }, chaleur: { nom: 'la chaleur', avec: 'au chaud', sans: 'au froid' } };
  var EXPERIENCES = {
    eau: { facteur: 'eau', depart: 'plant', question: 'Une plante a-t-elle besoin d’eau ?',
      obs: [{ id: 'fane', txt: 'Elle s’est fanée, puis elle a séché.' }, { id: 'sain', txt: 'Elle a poussé comme l’autre.' }, { id: 'pale', txt: 'Elle est devenue très longue et toute pâle.' }], bon: 'fane',
      conclusion: 'Sans eau, la plante se fane puis sèche. Une plante a besoin d’eau pour vivre.' },
    lumiere: { facteur: 'lumiere', depart: 'plant', question: 'Une plante a-t-elle besoin de lumière ?',
      obs: [{ id: 'sain', txt: 'Elle a poussé comme l’autre.' }, { id: 'pale', txt: 'Elle s’est allongée, toute pâle, avec de petites feuilles jaunes.' }, { id: 'graine', txt: 'Elle a disparu.' }], bon: 'pale',
      conclusion: 'Dans le noir, la plante s’étire pour chercher la lumière. Elle jaunit et s’épuise : sans lumière, elle ne peut pas fabriquer sa nourriture.' },
    chaleur: { facteur: 'chaleur', depart: 'graine', question: 'Une graine a-t-elle besoin de chaleur pour germer ?',
      obs: [{ id: 'sain', txt: 'Elle a germé comme l’autre.' }, { id: 'fane', txt: 'Elle a germé, puis la plante a séché.' }, { id: 'graine', txt: 'Elle n’a pas germé : elle est restée une graine.' }], bon: 'graine',
      conclusion: 'Au froid, la graine de haricot ne germe pas : elle attend. Il lui faut de l’eau et assez de chaleur.' }
  };
  // etat : les réglages du pot B, { eau, lumiere, chaleur }, chacun à 1 (comme le pot A) ou 0.
  function jugeExperience(x, etat) {
    var change = Object.keys(FACTEURS).filter(function (f) { return !etat[f]; });
    if (!change.length) return { ok: false, raison: 'rien' };
    if (change.length > 1) return { ok: false, raison: 'trop' };
    return change[0] === x.facteur ? { ok: true } : { ok: false, raison: 'autre', change: change[0] };
  }
  function aideExperience(x, j) {
    if (j.raison === 'rien') return 'Les deux pots sont pareils : on ne verra aucune différence. Change une chose pour le pot B.';
    if (j.raison === 'trop') return 'Tu as changé plusieurs choses. Si la plante B pousse mal, on ne saura pas pourquoi ! Change une seule chose.';
    return 'Tu as changé ' + FACTEURS[j.change].nom + ', mais la question porte sur ' + FACTEURS[x.facteur].nom + '.';
  }

  /* ───────── la pollinisation : l'abeille porte le pollen d'une fleur à une autre fleur de la même espèce ───────── */
  var ESPECES = {
    pommier: { court: 'pommier', fleur: 'fleur de pommier', du: 'de pommier', fruit: 'une pomme', couleur: '#ffe08a' },
    fraisier: { court: 'fraisier', fleur: 'fleur de fraisier', du: 'de fraisier', fruit: 'une fraise', couleur: '#ffb37a' },
    courgette: { court: 'courgette', fleur: 'fleur de courgette', du: 'de courgette', fruit: 'une courgette', couleur: '#ff9a3c' },
    tournesol: { court: 'tournesol', fleur: 'fleur de tournesol', du: 'de tournesol', fruit: 'des graines', couleur: '#ffd447' }
  };
  var JARDINS = {
    verger: ['pommier', 'fraisier', 'pommier', 'fraisier', 'pommier', 'fraisier'],
    ete: ['courgette:m', 'tournesol', 'courgette:f', 'courgette:f', 'tournesol', 'courgette:m', 'tournesol', 'courgette:f']
  };
  function jardin(nom) { return { pollen: null, de: -1, fleurs: JARDINS[nom].map(function (f) { var z = f.split(':'); return { esp: z[0], sexe: z[1] || '', fruit: false }; }) }; }
  // L'abeille se pose sur la fleur i. Rend le nouvel état et ce qui s'est passé :
  // 'pollinise' (la fleur donnera un fruit), 'pris' (elle emporte du pollen), 'mauvais' (pollen d'une autre espèce), 'attend' (fleur femelle, pas de pollen),
  // 'meme' (même fleur), 'fruit' (fleur femelle déjà pollinisée). Une fleur pollinisée garde son pollen : on ne peut donc jamais se retrouver coincé.
  // Les fruits ne grossissent qu'à la fin, quand toutes les fleurs ont reçu leur pollen.
  function butiner(e, i) {
    var f = e.fleurs[i], n = { pollen: e.pollen, de: e.de, fleurs: e.fleurs.map(function (x) { return { esp: x.esp, sexe: x.sexe, fruit: x.fruit }; }) }, effet;
    var donne = f.sexe !== 'f', recoit = f.sexe !== 'm' && !f.fruit;
    if (recoit && e.pollen === f.esp && e.de !== i) { n.fleurs[i].fruit = true; effet = 'pollinise'; if (donne) n.de = i; }
    else if (e.de === i) effet = 'meme';
    else if (donne) { effet = e.pollen && e.pollen !== f.esp && recoit ? 'mauvais' : 'pris'; n.pollen = f.esp; n.de = i; }
    else effet = f.fruit ? 'fruit' : e.pollen ? 'mauvais' : 'attend';
    return { etat: n, effet: effet };
  }
  function jardinFini(e) { return e.fleurs.every(function (f) { return f.fruit || f.sexe === 'm'; }); }

  /* ───────── les missions ───────── */
  // Les étapes d'une culture (4 ans) : le geste attendu, l'âge de la plante une fois le geste fait, la saison, et ce qu'on voit.
  var M4 = [
    { id: 'p4-radis', saison: 'printemps', type: 'pousse', titre: 'Semer', recolte: 'radis', plante: 'radis', semence: 'sachet', graine: 'une graine de radis',
      etapes: [
        { geste: 'eau', t: .3, dit: 'La graine boit, elle gonfle… et elle germe ! Une racine descend, deux petites feuilles sortent.' },
        { geste: 'soleil', t: .58, dit: 'Avec la lumière, les feuilles grandissent.' },
        { geste: 'eau', t: .82, dit: 'Regarde sous la terre : la racine grossit. C’est le radis !' },
        { geste: 'soleil', t: 1, dit: 'Le radis est tout rond et tout rose.' }],
      cueillir: 'Il est prêt ! Touche le radis pour le tirer de la terre.', bravo: 'Tu as fait pousser un radis, de la graine à la récolte !' },
    { id: 'p4-haricot', saison: 'printemps', type: 'ordre', titre: 'La vie du haricot', recolte: 'haricot',
      consigne: 'Comment pousse le haricot ? Touche les images dans l’ordre. Tout commence par la graine.',
      cartes: [{ img: ['plante', 'haricot', .05], nom: 'la graine' }, { img: ['plante', 'haricot', .34], nom: 'la jeune pousse' }, { img: ['plante', 'haricot', .76], nom: 'les fleurs' }, { img: ['plante', 'haricot', 1], nom: 'les haricots' }],
      bravo: 'La graine, la jeune pousse, les fleurs, puis les haricots : tu connais la vie de la plante !' },
    { id: 'p4-amis', saison: 'printemps', type: 'amis', titre: 'Les amis du jardin', recolte: 'coccinelle',
      manches: [
        { scene: 'scPucerons', q: 'Des pucerons piquent la plante. Qui vient les manger ?', bon: 'coccinelle', autres: ['abeille', 'verDeTerre'], bravo: 'Miam ! La coccinelle croque les pucerons.' },
        { scene: 'scFleur', q: 'La fleur est ouverte. Qui vient la butiner ?', bon: 'abeille', autres: ['herisson', 'verDeTerre'], bravo: 'Bzz ! L’abeille butine la fleur.' },
        { scene: 'scTerre', q: 'La terre est toute dure. Qui creuse des petits tunnels ?', bon: 'verDeTerre', autres: ['coccinelle', 'mesange'], bravo: 'Le ver de terre creuse : l’air et l’eau entrent dans la terre.' }],
      bravo: 'La coccinelle, l’abeille et le ver de terre sont les amis du jardin !' },

    { id: 'e4-tomate', saison: 'ete', type: 'pousse', titre: 'De la fleur au fruit', recolte: 'tomate', plante: 'tomate', semence: 'sachet', graine: 'une graine de tomate', debut: 'printemps',
      etapes: [
        { geste: 'eau', t: .26, saison: 'printemps', dit: 'La graine germe ! Une petite pousse sort de terre.' },
        { geste: 'soleil', t: .5, saison: 'printemps', dit: 'La tige monte et les feuilles s’ouvrent.' },
        { geste: 'eau', t: .76, saison: 'ete', dit: 'C’est l’été. Oh, des fleurs jaunes !' },
        { geste: 'soleil', t: .9, saison: 'ete', dit: 'Les fleurs sont devenues de petites tomates vertes.' },
        { geste: 'eau', t: 1, saison: 'ete', dit: 'Les tomates ont rougi : elles sont mûres.' }],
      cueillir: 'Touche les tomates pour les cueillir.', bravo: 'La fleur est devenue un fruit : une belle tomate rouge !' },
    { id: 'e4-ou', saison: 'ete', type: 'tri', titre: 'Où ça pousse ?', recolte: 'fraise', bacs: 'lieux', question: 'Où pousse {le} ?',
      objets: [
        { id: 'carotte', bac: 'sousTerre', dit: 'La carotte pousse sous la terre. On ne voit que ses feuilles !' },
        { id: 'pomme', bac: 'arbre', dit: 'La pomme pousse dans un arbre : le pommier.' },
        { id: 'salade', bac: 'surTerre', dit: 'La salade pousse sur la terre, bien au soleil.' },
        { id: 'pommeDeTerre', bac: 'sousTerre', dit: 'La pomme de terre se cache sous la terre.' },
        { id: 'cerise', bac: 'arbre', q: 'Où poussent les cerises ?', dit: 'Les cerises poussent dans un arbre : le cerisier.' },
        { id: 'fraise', bac: 'surTerre', dit: 'La fraise pousse sur la terre, tout près du sol.' }],
      bravo: 'Sous la terre, sur la terre ou dans un arbre : tu sais où regarder !' },
    { id: 'e4-amis', saison: 'ete', type: 'amis', titre: 'Au secours du jardin', recolte: 'herisson',
      manches: [
        { scene: 'scLimaces', q: 'Des limaces grignotent la salade. Qui vient les manger ?', bon: 'herisson', autres: ['abeille', 'coccinelle'], bravo: 'Le hérisson se régale de limaces, la nuit.' },
        { scene: 'scChenilles', q: 'Des chenilles mangent le chou. Qui vient les attraper ?', bon: 'mesange', autres: ['verDeTerre', 'abeille'], bravo: 'La mésange attrape les chenilles pour nourrir ses petits.' },
        { scene: 'scPucerons', q: 'Encore des pucerons ! Qui vient les manger ?', bon: 'coccinelle', autres: ['herisson', 'abeille'], bravo: 'La coccinelle est revenue : adieu les pucerons !' }],
      bravo: 'Le hérisson, la mésange et la coccinelle protègent le potager.' },

    { id: 'a4-citrouille', saison: 'automne', type: 'pousse', titre: 'La grosse citrouille', recolte: 'citrouille', plante: 'citrouille', semence: 'sachet', graine: 'une graine de citrouille', debut: 'printemps',
      etapes: [
        { geste: 'eau', t: .28, saison: 'printemps', dit: 'Au printemps, la graine germe.' },
        { geste: 'soleil', t: .56, saison: 'ete', dit: 'C’est l’été. La tige s’allonge sur le sol, avec de grandes feuilles.' },
        { geste: 'eau', t: .77, saison: 'ete', dit: 'Une grande fleur jaune s’ouvre.' },
        { geste: 'soleil', t: .89, saison: 'ete', dit: 'La fleur est devenue une petite citrouille, encore verte.' },
        { geste: 'eau', t: 1, saison: 'automne', dit: 'Voici l’automne : la citrouille est énorme et tout orange !' }],
      cueillir: 'Touche la citrouille pour la récolter.', bravo: 'Du printemps à l’automne : quelle patience, et quelle citrouille !' },
    { id: 'a4-fruits', saison: 'automne', type: 'tri', titre: 'Fruit ou légume ?', recolte: 'poireau', bacs: 'cuisine', question: '{Le} : avec les fruits ou avec les légumes ?',
      objets: [
        { id: 'pomme', bac: 'coupe', dit: 'La pomme est un fruit, sucré, avec des pépins.' },
        { id: 'carotte', bac: 'cagette', dit: 'La carotte est un légume : on mange sa racine.' },
        { id: 'poire', bac: 'coupe', dit: 'La poire est un fruit, sucré et juteux.' },
        { id: 'poireau', bac: 'cagette', dit: 'Le poireau est un légume : on mange ses feuilles.' },
        { id: 'fraise', bac: 'coupe', dit: 'La fraise est un fruit, rouge et sucré.' },
        { id: 'salade', bac: 'cagette', dit: 'La salade est un légume : on mange ses feuilles.' },
        { id: 'cerise', bac: 'coupe', dit: 'Les cerises sont des fruits, avec un noyau.' },
        { id: 'radis', bac: 'cagette', dit: 'Le radis est un légume qui croque.' }],
      bravo: 'Les fruits dans la coupe, les légumes dans la cagette : tout est rangé !' },
    { id: 'a4-tournesol', saison: 'automne', type: 'ordre', titre: 'La vie du tournesol', recolte: 'tournesol',
      consigne: 'Comment pousse le tournesol ? Touche les images dans l’ordre. Tout commence par la graine.',
      cartes: [{ img: ['plante', 'tournesol', .05], nom: 'la graine' }, { img: ['plante', 'tournesol', .36], nom: 'la jeune pousse' }, { img: ['plante', 'tournesol', .7], nom: 'le bouton' }, { img: ['plante', 'tournesol', 1], nom: 'la fleur' }],
      bravo: 'La graine, la jeune pousse, le bouton, puis la grande fleur jaune !' },

    { id: 'h4-tulipe', saison: 'hiver', type: 'pousse', titre: 'Le bulbe qui dort', recolte: 'tulipe', plante: 'tulipe', semence: 'bulbe', graine: 'un bulbe de tulipe', debut: 'automne',
      etapes: [
        { geste: 'eau', t: .27, saison: 'automne', dit: 'En automne, le bulbe fait des racines.' },
        { geste: 'dodo', t: .3, saison: 'hiver', dit: 'Chut ! C’est l’hiver. Sous la neige, le bulbe dort dans la terre.' },
        { geste: 'soleil', t: .68, saison: 'printemps', dit: 'Le printemps revient ! Les feuilles sortent de terre.' },
        { geste: 'eau', t: .88, saison: 'printemps', dit: 'Un bouton monte au bout de la tige.' },
        { geste: 'soleil', t: 1, saison: 'printemps', dit: 'La tulipe s’ouvre !' }],
      cueillir: 'Touche la tulipe pour la cueillir.', bravo: 'Le bulbe a dormi tout l’hiver, et il a fleuri au printemps.' },
    { id: 'h4-ou', saison: 'hiver', type: 'tri', titre: 'Sous la terre ?', recolte: 'poire', bacs: 'lieux', question: 'Où pousse {le} ?',
      objets: [
        { id: 'radis', bac: 'sousTerre', dit: 'Le radis grossit sous la terre.' },
        { id: 'poire', bac: 'arbre', dit: 'La poire pousse dans un arbre : le poirier.' },
        { id: 'citrouille', bac: 'surTerre', dit: 'La citrouille pousse sur la terre : elle est posée sur le sol.' },
        { id: 'oignon', bac: 'sousTerre', dit: 'L’oignon grossit dans la terre.' },
        { id: 'tomate', bac: 'surTerre', dit: 'La tomate pousse sur la terre, accrochée à sa tige.' },
        { id: 'pomme', bac: 'arbre', dit: 'La pomme pousse dans un arbre : le pommier.' }],
      bravo: 'Bravo ! Tu sais où pousse chaque fruit et chaque légume.' },
    { id: 'h4-pommier', saison: 'hiver', type: 'ordre', titre: 'Le pommier et les saisons', recolte: 'pomme',
      consigne: 'Le pommier change avec les saisons. Touche les images dans l’ordre. Tout commence en hiver : l’arbre n’a plus de feuilles.',
      cartes: [{ img: ['pommier', 'hiver'], nom: 'l’hiver' }, { img: ['pommier', 'printemps'], nom: 'le printemps' }, { img: ['pommier', 'ete'], nom: 'l’été' }, { img: ['pommier', 'automne'], nom: 'l’automne' }],
      aides: ['En hiver, le pommier dort : il n’a pas de feuilles.', 'Au printemps, il se couvre de fleurs.', 'En été, les fleurs sont devenues de petites pommes vertes.', 'En automne, les pommes sont mûres.'],
      bravo: 'L’hiver, le printemps, l’été, l’automne… et tout recommence !' }
  ];

  var M7 = [
    { id: 'p7-eau', saison: 'printemps', type: 'experience', titre: 'Expérience : l’eau', recolte: 'haricot', exp: 'eau', bravo: 'Expérience réussie : tu as changé une seule chose, et tu as bien observé.' },
    { id: 'p7-verger', saison: 'printemps', type: 'butinage', titre: 'L’abeille au verger', recolte: 'abeille', jardin: 'verger',
      consigne: 'Guide l’abeille de fleur en fleur. Pour qu’une fleur donne un fruit, il lui faut le pollen d’une autre fleur de la même espèce.',
      bravo: 'Chaque fleur a reçu le bon pollen : les pommes et les fraises peuvent grossir.' },
    { id: 'p7-cal', saison: 'printemps', type: 'calendrier', titre: 'Semer au printemps', recolte: 'petitPois',
      questions: [{ plante: 'radis', sens: 'recolte', mois: 2 }, { plante: 'petitPois', sens: 'recolte', mois: 2 }, { plante: 'carotte', sens: 'recolte', mois: 3 }],
      bravo: 'Tu sais lire le calendrier du jardinier : semer au printemps, récolter plus tard.' },

    { id: 'e7-lumiere', saison: 'ete', type: 'experience', titre: 'Expérience : la lumière', recolte: 'tournesol', exp: 'lumiere', bravo: 'Belle expérience ! Les plantes vertes ont besoin de lumière.' },
    { id: 'e7-courgette', saison: 'ete', type: 'butinage', titre: 'Fleurs de courgette', recolte: 'courgette', jardin: 'ete',
      consigne: 'La courgette a deux sortes de fleurs. La fleur mâle donne le pollen. La fleur femelle, avec une mini-courgette derrière elle, le reçoit. Guide l’abeille !',
      bravo: 'Le pollen des fleurs mâles est arrivé sur les fleurs femelles : les courgettes vont pousser.' },
    { id: 'e7-betes', saison: 'ete', type: 'betes', titre: 'Amis ou gourmands ?', recolte: 'coccinelle', bacs: 'betes', question: '{Le} : ami du jardin, ou gourmand ?',
      objets: [
        { id: 'abeille', bac: 'ami', dit: 'L’abeille porte le pollen de fleur en fleur : grâce à elle, les fleurs donnent des fruits.' },
        { id: 'limace', bac: 'gourmand', dit: 'La limace grignote les jeunes feuilles, surtout la nuit et quand il pleut.' },
        { id: 'coccinelle', bac: 'ami', dit: 'La coccinelle dévore des dizaines de pucerons par jour.' },
        { id: 'puceron', bac: 'gourmand', dit: 'Le puceron pique les tiges pour boire la sève de la plante.' },
        { id: 'verDeTerre', bac: 'ami', dit: 'Le ver de terre aère et mélange la terre : les racines y poussent mieux.' },
        { id: 'chenille', bac: 'gourmand', dit: 'La chenille mange beaucoup de feuilles… avant de devenir un papillon.' },
        { id: 'herisson', bac: 'ami', dit: 'La nuit, le hérisson mange des limaces et des insectes.' },
        { id: 'escargot', bac: 'gourmand', dit: 'L’escargot râpe les feuilles tendres avec sa langue.' }],
      manches: [
        { scene: 'scPucerons', q: 'Des pucerons boivent la sève de cette plante. Qui peut l’aider ?', bon: 'coccinelle', autres: ['abeille', 'verDeTerre'], bravo: 'La coccinelle et ses larves mangent les pucerons.' },
        { scene: 'scLimaces', q: 'Les limaces dévorent la salade. Qui les chasse, la nuit ?', bon: 'crapaud', autres: ['abeille', 'chenille'], bravo: 'Le crapaud sort la nuit et gobe les limaces.' },
        { scene: 'scChenilles', q: 'Des chenilles mangent le chou. Qui les attrape ?', bon: 'mesange', autres: ['escargot', 'verDeTerre'], bravo: 'Une famille de mésanges mange des centaines de chenilles au printemps.' }],
      bravo: 'Un jardin plein de vie se défend tout seul : les gourmands nourrissent les amis du jardin.' },

    { id: 'a7-parties', saison: 'automne', type: 'parties', titre: 'Les parties de la plante', recolte: 'carotte', planche: true, bacs: 'parties', question: 'Quelle partie de la plante mange-t-on dans {le} ?',
      objets: [
        { id: 'carotte', bac: 'racine', dit: 'La carotte est une racine : la plante y garde ses réserves.' },
        { id: 'salade', bac: 'feuille', dit: 'Dans la salade, on mange les feuilles.' },
        { id: 'tomate', bac: 'fruit', dit: 'Pour le botaniste, la tomate est un fruit : elle vient d’une fleur et contient des graines. À la cuisine, on la range avec les légumes.' },
        { id: 'chouFleur', bac: 'fleur', dit: 'Le chou-fleur, ce sont des boutons de fleurs, cueillis avant qu’ils s’ouvrent.' },
        { id: 'petitPois', bac: 'graines', dit: 'Les petits pois sont des graines, rangées dans leur gousse.' },
        { id: 'asperge', bac: 'tige', dit: 'L’asperge est une jeune tige, cueillie dès qu’elle sort de terre.' }],
      bravo: 'Racine, tige, feuille, fleur, fruit, graine : on mange toutes les parties des plantes !' },
    { id: 'a7-compost', saison: 'automne', type: 'compost', titre: 'Le compost', recolte: 'verDeTerre', bacs: 'compost', question: '{Le} : au compost, ou pas ?',
      objets: [
        { id: 'epluchures', bac: 'bacCompost', dit: 'Les épluchures se décomposent vite : les petites bêtes du compost les adorent.' },
        { id: 'bouteille', bac: 'poubelle', dit: 'Le plastique ne se décompose pas : il va dans le bac de tri.' },
        { id: 'trognon', bac: 'bacCompost', dit: 'Le trognon de pomme vient d’une plante : il retourne à la terre.' },
        { id: 'canette', bac: 'poubelle', dit: 'Le métal ne nourrit pas la terre : on le recycle.' },
        { id: 'feuillesMortes', bac: 'bacCompost', dit: 'Les feuilles mortes, bien sèches, équilibrent les épluchures humides.' },
        { id: 'pile', bac: 'poubelle', dit: 'Surtout pas ! Une pile contient des produits dangereux : on la rapporte au magasin.' },
        { id: 'marcCafe', bac: 'bacCompost', dit: 'Le marc de café se décompose très bien, avec son filtre en papier.' },
        { id: 'coquilleOeuf', bac: 'bacCompost', dit: 'Écrasées, les coquilles d’œuf se mêlent peu à peu au compost.' }],
      consigne: 'Que devient le compost ? Touche les images dans l’ordre.',
      cartes: [
        { img: ['dessin', 'compost1'], nom: 'On dépose', dit: 'On dépose les épluchures et les feuilles mortes dans le bac.' },
        { img: ['dessin', 'compost2'], nom: 'Les petites bêtes', dit: 'Les vers, les cloportes et de minuscules champignons les mangent et les transforment.' },
        { img: ['dessin', 'compost3'], nom: 'Le compost', dit: 'Après plusieurs mois, tout est devenu du compost : brun, fin, avec une odeur de forêt.' },
        { img: ['dessin', 'compost4'], nom: 'Au jardin', dit: 'On l’étale au pied des plantes : il nourrit la terre.' }],
      bravo: 'Rien ne se perd : les restes des plantes redeviennent de la terre, qui nourrit de nouvelles plantes.' },
    { id: 'a7-cal', saison: 'automne', type: 'calendrier', titre: 'Prévoir ses récoltes', recolte: 'citrouille',
      questions: [{ plante: 'citrouille', sens: 'semis', mois: 9 }, { plante: 'mache', sens: 'recolte', mois: 8 }, { plante: 'ail', sens: 'recolte', mois: 10 }],
      bravo: 'Un bon jardinier prévoit : il compte les mois, même par-dessus l’hiver.' },

    { id: 'h7-chaleur', saison: 'hiver', type: 'experience', titre: 'Expérience : la chaleur', recolte: 'tomate', exp: 'chaleur', bravo: 'Voilà pourquoi, à la fin de l’hiver, on sème les tomates au chaud dans la maison.' },
    { id: 'h7-parties', saison: 'hiver', type: 'parties', titre: 'Qu’est-ce qu’on mange ?', recolte: 'pommeDeTerre', bacs: 'parties', question: 'Quelle partie de la plante mange-t-on dans {le} ?',
      objets: [
        { id: 'betterave', bac: 'racine', dit: 'La betterave est une racine, gonflée de réserves sucrées.' },
        { id: 'epinard', bac: 'feuille', dit: 'Dans l’épinard, on mange les feuilles.' },
        { id: 'artichaut', bac: 'fleur', dit: 'L’artichaut est un gros bouton de fleur. Si on le laisse, il s’ouvre en fleur violette.' },
        { id: 'courgette', bac: 'fruit', dit: 'La courgette vient d’une fleur et contient des graines : c’est un fruit pour le botaniste.' },
        { id: 'mais', bac: 'graines', dit: 'Chaque grain de maïs est une graine.' },
        { id: 'pommeDeTerre', bac: 'tige', dit: 'Surprise ! La pomme de terre est un tubercule : une tige gonflée de réserves, qui pousse sous la terre.' },
        { id: 'haricot', bac: 'fruit', dit: 'Le haricot vert est une gousse : un fruit, avec ses graines à l’intérieur.' },
        { id: 'poireau', bac: 'feuille', dit: 'Le blanc du poireau, ce sont des feuilles serrées les unes contre les autres.' }],
      bravo: 'Même la pomme de terre ne te piège plus : tu es un vrai botaniste !' },
    { id: 'h7-cal', saison: 'hiver', type: 'calendrier', titre: 'Le plan de l’année', recolte: 'poireau',
      questions: [{ plante: 'poireau', sens: 'recolte', mois: 2 }, { plante: 'tomate', sens: 'semis', mois: 6 }, { plante: 'pommeDeTerre', sens: 'recolte', mois: 3 }],
      bravo: 'L’hiver, le jardinier prépare son année : ton plan de potager est prêt.' }
  ];

  var P = {
    SAISONS: SAISONS, MOIS: MOIS, SAISON_DU_MOIS: SAISON_DU_MOIS, NOMS: NOMS, RECOLTES: RECOLTES, BACS: BACS, PARTIES: PARTIES, CULTURES: CULTURES,
    FACTEURS: FACTEURS, EXPERIENCES: EXPERIENCES, ESPECES: ESPECES, JARDINS: JARDINS, MISSIONS: { 4: M4, 7: M7 },
    moisCible: moisCible, moisDepart: moisDepart, texteCalendrier: texteCalendrier, aideCalendrier: aideCalendrier,
    jugeExperience: jugeExperience, aideExperience: aideExperience, jardin: jardin, butiner: butiner, jardinFini: jardinFini
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = P; else racine.Potager = P;
})(typeof window !== 'undefined' ? window : this);
