// Le cirque des mots, pour les plus grands : douze numéros de grammaire et de conjugaison (CM1, CM2, 6e).
// Ajoutés aux numéros de donnees.js (clef 9). Lu par le jeu et par verifier.js, qui refait chaque réponse de son côté.
(function (racine) {
  'use strict';
  var noeud = typeof module !== 'undefined' && module.exports, D = noeud ? require('./donnees.js') : racine.Cirque;
  var O = D.outils, melange = D.melange, maj = O.maj, g = O.g;
  function sans(t, x) { return t.filter(function (y) { return y !== x; }); }
  function uniques(t) { return t.filter(function (x, i) { return t.indexOf(x) === i; }); }
  // un dessin seulement si la phrase parle de ce qu'il montre
  var DESSINS = [['clown', /clown/i], ['lion', /\blions?\b/i], ['tigre', /tigre/i], ['lapin', /lapin/i], ['chapeau', /chapeau/i], ['balle', /\bballes?\b/i], ['trompette', /trompette|fanfare/i], ['tambour', /tambour|musiciens/i], ['chapiteau', /chapiteau|cirque/i]];
  function dessin(t) { for (var i = 0; i < DESSINS.length; i++) if (DESSINS[i][1].test(t)) return DESSINS[i][0]; }
  function choix(o, bon, rng, pourquoi) { return melange(o, rng).map(function (t) { return { t: t, aide: t === bon || !pourquoi ? undefined : pourquoi(t) }; }); }
  function rang(o, bon) { return o.map(function (x) { return x.t; }).indexOf(bon); }
  function phrase(avant, mot, apres) { return (avant + (/’$/.test(avant) || !avant ? '' : ' ') + mot + (/^[.,]/.test(apres) ? '' : ' ') + apres); }

  /* ───────── les petits mots qui se ressemblent ───────── */
  // [avant, le mot, après, les autres réponses]
  var HOMO = {
    a: [['Le clown', 'a', 'un nez rouge.', 'à as'], ['Nina', 'a', 'gagné un paquet de bonbons.', 'à as'], ['Le magicien donne une colombe', 'à', 'sa cousine.', 'a as'], ['La troupe arrive', 'à', 'midi.', 'a as'], ['Tu', 'as', 'un beau costume.', 'a à'], ['Tu', 'as', 'trouvé ma balle.', 'a à']],
    et: [['Le lion', 'et', 'le tigre dorment.', 'est es'], ['Nina saute', 'et', 'retombe sur ses pieds.', 'est es'], ['La piste', 'est', 'ronde.', 'et es'], ['Le clown', 'est', 'tombé dans la sciure.', 'et es'], ['Tu', 'es', 'en retard pour la parade.', 'et est'], ['Tu', 'es', 'mon acrobate préféré.', 'et est']],
    on: [['Ce soir,', 'on', 'dîne sous le chapiteau.', 'ont on_a'], ['Au cirque,', 'on', 'mange des gaufres.', 'ont on_a'], ['Les chevaux', 'ont', 'soif.', 'on on_n’a'], ['Les acrobates', 'ont', 'salué le public.', 'on on_a'], ['Ici,', 'on n’a', 'jamais peur.', 'on_a ont'], ['Dans la cage,', 'on n’a', 'pas beaucoup de place.', 'on_a ont']],
    son: [['Le clown cherche', 'son', 'chapeau.', 'sont sons'], ['Nina répète', 'son', 'numéro.', 'sont sons'], ['Les gradins', 'sont', 'pleins.', 'son sons'], ['Les lions', 'sont', 'rentrés dans leur cage.', 'son sons'], ['La trompette fait des', 'sons', 'très aigus.', 'son sont'], ['J’entends les', 'sons', 'du tambour.', 'son sont']],
    ces: [['Regarde le trapèze :', 'c’est', 'très haut.', 's’est ses'], ['Marcher sur un fil,', 'c’est', 'difficile.', 's’est ces'], ['Le clown', 's’est', 'caché sous la table.', 'c’est ces'], ['La jongleuse', 's’est', 'trompée de balle.', 'c’est ses'], ['Nina enlève', 'ses', 'chaussons de danse.', 'c’est s’est'], ['Qui a peint', 'ces', 'affiches ?', 'c’est s’est']],
    ou: [['Tu préfères le lion', 'ou', 'le tigre ?', 'où août'], ['On joue dehors', 'ou', 'sous le chapiteau.', 'où août'], ['Voici la roulotte', 'où', 'dort le magicien.', 'ou août'], ['Je sais', 'où', 'est caché le lapin.', 'ou août'], ['Nous partons en', 'août', 'pour l’Espagne.', 'ou où']],
    ce: [['Je connais', 'ce', 'magicien.', 'se ceux'], ['Nous adorons', 'ce', 'spectacle.', 'se ceux'], ['Le lion', 'se', 'couche.', 'ce ceux'], ['Les acrobates', 'se', 'préparent.', 'ce ceux'], ['Voici', 'ceux', 'qui jouent du tambour.', 'ce se'], ['Bravo à', 'ceux', 'qui ont gagné.', 'ce se']],
    la: [['Le clown pose', 'la', 'balle.', 'là l’a'], ['Nina ouvre', 'la', 'malle.', 'là l’a'], ['C’est', 'là', 'que dort le lion.', 'la l’a'], ['Attends-moi', 'là', ', près du rideau.', 'la l’a'], ['Cette balle, le clown', 'l’a', 'perdue.', 'la là'], ['Ton affiche, Tom', 'l’a', 'collée au mur.', 'la là']],
    leur: [['Les clowns rangent', 'leur', 'tambour.', 'leurs l’heure'], ['Le dompteur', 'leur', 'donne à manger.', 'leurs l’heure'], ['Les jongleurs rangent', 'leurs', 'balles.', 'leur l’heure'], ['Les danseuses lavent', 'leurs', 'costumes.', 'leur l’heure'], ['C’est', 'l’heure', 'du spectacle.', 'leur leurs'], ['Nina regarde', 'l’heure', 'à sa montre.', 'leur leurs']],
    peu: [['Le magicien', 'peut', 'disparaître.', 'peux peu'], ['Nina', 'peut', 'marcher sur les mains.', 'peux peu'], ['Je', 'peux', 'porter les costumes.', 'peut peu'], ['Tu', 'peux', 'entrer.', 'peut peu'], ['Il reste un', 'peu', 'de place.', 'peut peux'], ['Le lion a', 'peu', 'dormi.', 'peut peux']],
    quel: [['Je me demande', 'quel', 'numéro tu préfères.', 'quelle quels qu’elle'], ['Dis-moi', 'quelle', 'affiche te plaît.', 'quel quelles qu’elle'], ['Devine', 'quels', 'animaux vont entrer.', 'quel quelles qu’elle'], ['Raconte-moi', 'quelles', 'histoires tu connais.', 'quels quelle qu’elle'], ['Nina dit', 'qu’elle', 'a le vertige.', 'quel quelle quelles'], ['Je crois', 'qu’elle', 'va gagner.', 'quel quelle quelles']]
  };
  var TRUC = {
    a: 'C’est le verbe avoir : on peut dire « avait ». On écrit « a ».', 'à': 'On ne peut pas dire « avait » : ce n’est pas le verbe avoir. On écrit « à ».', as: 'C’est le verbe avoir avec « tu » : on écrit « as ».',
    et: 'On peut dire « et puis » : on écrit « et ».', est: 'C’est le verbe être : on peut dire « était ». On écrit « est ».', es: 'C’est le verbe être avec « tu » : on écrit « es ».',
    on: 'On peut dire « il » à la place : on écrit « on ».', ont: 'C’est le verbe avoir : on peut dire « avaient ». On écrit « ont ».',
    son: 'On peut dire « mon » : on écrit « son ».', sont: 'C’est le verbe être : on peut dire « étaient ». On écrit « sont ».', sons: 'Un son, des sons : c’est le nom de ce que l’on entend. On écrit « sons ».',
    'c’est': 'On peut dire « cela est » : on écrit « c’est ».', 's’est': 'Avec « je », on dirait « je me suis… » : on écrit « s’est ».', ses: 'On peut dire « mes » : on écrit « ses ».', ces: 'On montre plusieurs choses. Une seule, ce serait « cette ». On écrit « ces ».',
    ou: 'On peut dire « ou bien » : on écrit « ou », sans accent.', 'où': 'On parle d’un lieu : on écrit « où », avec un accent.', 'août': 'C’est le nom d’un mois : on écrit « août ».',
    ce: 'Il est devant un nom, on peut dire « un » : on écrit « ce ».', se: 'Il est devant un verbe. Avec « je », on dirait « je me… ». On écrit « se ».', ceux: 'On parle de plusieurs personnes. Au féminin, ce serait « celles ». On écrit « ceux ».',
    la: 'On peut dire « une » : on écrit « la ».', 'là': 'On peut dire « ici » : on écrit « là », avec un accent.', 'l’a': 'On peut dire « l’avait » : on écrit « l’a ».',
    leurs: 'Le nom qui suit est au pluriel : on écrit « leurs ».', 'l’heure': 'On parle du temps, de l’horloge : on écrit « l’heure ».',
    peut: 'C’est le verbe pouvoir, on peut dire « pouvait » : on écrit « peut ».', peux: 'C’est le verbe pouvoir avec « je » ou « tu » : on écrit « peux ».', peu: 'C’est le contraire de « beaucoup » : on écrit « peu ».',
    'qu’elle': 'On peut dire « qu’il » : on écrit « qu’elle ».'
  };
  function truc(x) {
    var m = x[1];
    if (m === 'on a') return 'On peut dire « il a » : on écrit « on a ».';
    if (m === 'on n’a') return 'Il y a « ' + (/^jamais/.test(x[2]) ? 'jamais' : 'pas') + ' » : la négation a deux morceaux. On écrit « on n’a ».';
    if (m === 'leur') return /^donne/.test(x[2]) ? 'Devant un verbe, on peut dire « lui ». Ce « leur » ne prend jamais de s.' : 'Le nom qui suit est au singulier : on écrit « leur ».';
    if (/^quel/.test(m)) return g(maj(m)) + ' s’accorde avec le nom ' + g(x[2].split(' ')[0]) + ' : ' + { quel: 'masculin singulier', quelle: 'féminin singulier', quels: 'masculin pluriel', quelles: 'féminin pluriel' }[m] + '.';
    return TRUC[m];
  }

  /* ───────── conjuguer ───────── */
  var SUJETS = [{ t: 'Je', p: 0 }, { t: 'Tu', p: 1 }, { t: 'Nina', p: 2, comme: 'elle' }, { t: 'Le clown', p: 2, comme: 'il' }, { t: 'Nous', p: 3 }, { t: 'Vous', p: 4 }, { t: 'Les acrobates', p: 5, comme: 'ils' }];
  var PRONOM = ['je', 'tu', 'il', 'nous', 'vous', 'ils'];
  function debut(s, f) { return s.t === 'Je' && O.voyelle(f) ? 'J’' : s.t; }
  function avecPronom(p, f) { return p === 0 && O.voyelle(f) ? 'j’' + f : PRONOM[p] + ' ' + f; }
  // verbe, radical du futur, radical inventé (la faute à éviter), la suite
  var FUTUR = [
    ['être', 'ser', 'êtr', 'sous le chapiteau'], ['avoir', 'aur', 'avoir', 'une surprise'], ['aller', 'ir', 'aller', 'au cirque'], ['faire', 'fer', 'fair', 'un tour de magie'], ['voir', 'verr', 'voir', 'les lions'],
    ['venir', 'viendr', 'venir', 'à la parade'], ['pouvoir', 'pourr', 'pouvoir', 'essayer le trapèze'], ['vouloir', 'voudr', 'vouloir', 'un billet'], ['savoir', 'saur', 'savoir', 'jongler'], ['tenir', 'tiendr', 'tenir', 'la corde'],
    ['courir', 'courr', 'courir', 'très vite'], ['envoyer', 'enverr', 'envoyer', 'une carte'], ['jouer', 'jouer', 'jour', 'du tambour'], ['crier', 'crier', 'crir', 'très fort'], ['oublier', 'oublier', 'oublir', 'la musique'], ['prendre', 'prendr', 'prender', 'la trompette'], ['finir', 'finir', 'finisser', 'le numéro']
  ];
  var FIN_F = ['ai', 'as', 'a', 'ons', 'ez', 'ont'];
  // verbe, « nous » au présent, radical inventé, la suite
  var IMPARFAIT = [
    ['être', '', 'soy', 'sur la piste'], ['faire', 'faisons', 'fes', 'des pirouettes'], ['manger', 'mangeons', 'mang', 'une gaufre'], ['nager', 'nageons', 'nag', 'avec les otaries'], ['lancer', 'lançons', 'lanc', 'trois balles'], ['avancer', 'avançons', 'avanc', 'sur le fil'],
    ['finir', 'finissons', 'fin', 'le numéro'], ['grandir', 'grandissons', 'grand', 'dans une roulotte'], ['prendre', 'prenons', 'prend', 'la trompette'], ['voir', 'voyons', 'voi', 'les lions'], ['boire', 'buvons', 'boiv', 'du lait'], ['dire', 'disons', 'dit', 'bonjour'],
    ['venir', 'venons', 'vien', 'au cirque'], ['dormir', 'dormons', 'dormiss', 'sous le chapiteau'], ['crier', 'crions', 'cry', 'très fort'], ['travailler', 'travaillons', 'travail', 'le matin']
  ];
  var FIN_I = ['ais', 'ais', 'ait', 'ions', 'iez', 'aient'];
  function imparfait(v, p) {
    if (v[0] === 'être') return 'ét' + FIN_I[p];
    var r = v[1].slice(0, -3); if (p === 3 || p === 4) r = r.replace(/ge$/, 'g').replace(/ç$/, 'c');
    return r + FIN_I[p];
  }
  function fauxImparfait(v, p) {
    if (p === 3 || p === 4) {       // nous crions, vous crions : la forme du présent, sans le i
      if (/^(crier|travailler)$/.test(v[0])) return v[1].slice(0, -3) + (p === 3 ? 'ons' : 'ez');
      if (/^(manger|nager|lancer|avancer)$/.test(v[0])) return v[1].slice(0, -3) + FIN_I[p];
    }
    return v[2] + FIN_I[p];
  }
  function conjugue(temps, v, s, bon, fauxF, forme, regle, rng) {
    var autres = [], p, o;
    for (p = 0; p < 6; p++) if (forme(p) !== bon) autres.push(forme(p));
    o = [bon, fauxF].concat(melange(uniques(autres), rng).slice(0, 2));
    o = choix(o, bon, rng, function (t) {
      for (var q = 0; q < 6; q++) if (forme(q) === t) return 'On écrit ' + g(avecPronom(q, t)) + '. ' + (s.comme ? g(s.t) + ', c’est comme ' + g(s.comme) + ' : ' : 'Avec ' + g(s.t.toLowerCase()) + ', ') + 'il faut ' + g(bon) + '.';
      return regle + ' On écrit ' + g(bon) + '.';
    });
    return { style: 'mots', consigne: 'Conjugue ' + temps + '.', support: { avant: debut(s, bon), apres: v[3] + '.', note: 'verbe ' + v[0], img: dessin(s.t + ' ' + v[3]) }, options: o, bonne: rang(o, bon),
      aide: regle + ' On écrit ' + g(bon) + '.', bilan: phrase(debut(s, bon), bon, v[3] + '.') };
  }
  // passé simple : verbe, singulier, pluriel, formes inventées, imparfait, sujet singulier, pluriel, la suite
  var SIMPLE = [
    ['chanter', 'chanta', 'chantèrent', 'chantit', 'chantirent', 'chant', 'Nina', 'Les clowns', 'devant le roi'], ['tomber', 'tomba', 'tombèrent', 'tombit', 'tombirent', 'tomb', 'Le clown', 'Les clowns', 'dans la sciure'],
    ['sauter', 'sauta', 'sautèrent', 'sautit', 'sautirent', 'saut', 'Le tigre', 'Les tigres', 'dans le cerceau'], ['finir', 'finit', 'finirent', 'finissa', 'finissèrent', 'finiss', 'Le magicien', 'Les magiciens', 'le numéro'],
    ['prendre', 'prit', 'prirent', 'prena', 'prenèrent', 'pren', 'Le jongleur', 'Les jongleurs', 'les balles'], ['faire', 'fit', 'firent', 'faisa', 'faisèrent', 'fais', 'L’acrobate', 'Les acrobates', 'une pirouette'],
    ['voir', 'vit', 'virent', 'voya', 'voyèrent', 'voy', 'Le lion', 'Les lions', 'une souris'], ['venir', 'vint', 'vinrent', 'vena', 'venèrent', 'ven', 'Le roi', 'Les rois', 'au cirque'],
    ['être', 'fut', 'furent', 'éta', 'étèrent', 'ét', 'La dresseuse', 'Les dresseuses', 'très courageuse'], ['avoir', 'eut', 'eurent', 'avut', 'avurent', 'av', 'Le lapin', 'Les lapins', 'très peur'],
    ['pouvoir', 'put', 'purent', 'pouva', 'pouvèrent', 'pouv', 'Le singe', 'Les singes', 'sortir de la cage'], ['courir', 'courut', 'coururent', 'coura', 'courèrent', 'cour', 'Le cheval', 'Les chevaux', 'autour de la piste'],
    ['entendre', 'entendit', 'entendirent', 'entenda', 'entendèrent', 'entend', 'Le dompteur', 'Les dompteurs', 'un bruit étrange'], ['dire', 'dit', 'dirent', 'disa', 'disèrent', 'dis', 'La voyante', 'Les voyantes', 'la vérité']
  ];
  // impératif : verbe, tu, nous, vous, les fautes à éviter, la suite, la raison
  var ORDRES = [
    ['manger', 'mange', 'mangeons', 'mangez', 'manges', 'manger', 'lentement', 'er'], ['sauter', 'saute', 'sautons', 'sautez', 'sautes', 'sauter', 'plus haut', 'er'], ['écouter', 'écoute', 'écoutons', 'écoutez', 'écoutes', 'écouter', 'la musique', 'er'],
    ['fermer', 'ferme', 'fermons', 'fermez', 'fermes', 'fermer', 'cette malle', 'er'], ['finir', 'finis', 'finissons', 'finissez', 'fini', 'finir', 'le numéro', 's'], ['prendre', 'prends', 'prenons', 'prenez', 'prend', 'prendez', 'cette corde', 's'],
    ['venir', 'viens', 'venons', 'venez', 'vient', 'venir', 'sur la piste', 's'], ['faire', 'fais', 'faisons', 'faites', 'fait', 'faisez', 'une pirouette', 's'], ['dire', 'dis', 'disons', 'dites', 'dit', 'disez', 'la vérité', 's'],
    ['aller', 'va', 'allons', 'allez', 'vas', 'aller', 'au trapèze', 'va'], ['être', 'sois', 'soyons', 'soyez', 'es', 'êtes', 'à l’heure', 'x'], ['avoir', 'aie', 'ayons', 'ayez', 'as', 'avez', 'confiance', 'x']
  ];

  /* ───────── le passé composé ───────── */
  var QUI = [['Le lion', 'ms'], ['Nina', 'fs'], ['La jongleuse', 'fs'], ['Les clowns', 'mp'], ['Les danseuses', 'fp'], ['Nina et Léa', 'fp'], ['Tom et Nina', 'mp']];
  var PARTICIPES = [
    ['tomber', 'être', 'tombé', 'dans le filet'], ['arriver', 'être', 'arrivé', 'en retard'], ['partir', 'être', 'parti', 'en voyage'], ['venir', 'être', 'venu', 'à pied'], ['entrer', 'être', 'entré', 'sur la piste'],
    ['sauter', 'avoir', 'sauté', 'très haut'], ['danser', 'avoir', 'dansé', 'sur un fil'], ['jouer', 'avoir', 'joué', 'du tambour'], ['perdre', 'avoir', 'perdu', 'la clef'], ['finir', 'avoir', 'fini', 'le numéro']
  ];
  var AUX = { 'être': ['est', 'sont'], avoir: ['a', 'ont'] }, GN = { ms: 'masculin singulier', fs: 'féminin singulier', mp: 'masculin pluriel', fp: 'féminin pluriel' };
  function formes(x) { return [x, x + 'e', x + 's', x + 'es']; }
  function accordeP(x, gn) { return formes(x)[['ms', 'fs', 'mp', 'fp'].indexOf(gn)]; }

  /* ───────── remplacer par un pronom ───────── */
  // sujet et verbe, le groupe à remplacer, le pronom, les autres réponses
  var PRONOMS = [
    ['Le clown', 'lance', 'le ballon', 'le', 'la les lui'], ['Nina', 'connaît', 'ce magicien', 'le', 'la les lui'], ['Le jongleur', 'lance', 'la balle', 'la', 'le les lui'], ['Tom', 'regarde', 'cette affiche', 'la', 'le les lui'],
    ['Le dompteur', 'nourrit', 'les lions', 'les', 'le la leur'], ['Le public', 'regarde', 'ses clowns préférés', 'les', 'le lui leur'], ['Le clown', 'parle', 'à la jongleuse', 'lui', 'la leur les'], ['Le directeur', 'répond', 'au musicien', 'lui', 'le leur les'],
    ['Nina', 'ressemble', 'à son grand-père', 'lui', 'le leur la'], ['Le magicien', 'parle', 'aux enfants', 'leur', 'les lui le'], ['Tom', 'téléphone', 'à ses parents', 'leur', 'les lui le'], ['La dresseuse', 'sourit', 'aux tigres', 'leur', 'les lui le'],
    ['La troupe', 'va', 'au cirque', 'y', 'le lui leur'], ['Le lapin', 'retourne', 'dans son chapeau', 'y', 'le lui en'], ['Le lion', 'mange', 'de la viande', 'en', 'lui leur y'], ['Le clown', 'parle', 'de son voyage', 'en', 'le lui leur']
  ];
  var VERBE_A = { parle: 'parler à quelqu’un', 'répond': 'répondre à quelqu’un', ressemble: 'ressembler à quelqu’un', 'téléphone': 'téléphoner à quelqu’un', sourit: 'sourire à quelqu’un' };
  function pourquoiPronom(x) {
    var m = x[3], G = g(x[2]);
    if (m === 'y') return G + ' indique un lieu : on le remplace par « y ».';
    if (m === 'en') return G + ' commence par « ' + (/^de la/.test(x[2]) ? 'de la' : 'de') + ' » : on le remplace par « en ».';
    if (m === 'lui' || m === 'leur') return 'On dit ' + g(VERBE_A[x[1]]) + '. ' + G + ' est au ' + (m === 'lui' ? 'singulier : « lui ».' : 'pluriel : « leur ».');
    return G + ' suit directement le verbe, sans « à ». Il est au ' + { le: 'masculin singulier : « le ».', la: 'féminin singulier : « la ».', les: 'pluriel : « les ».' }[m];
  }

  /* ───────── les groupes de la phrase ───────── */
  var GROUPES = [
    'S:Le jongleur/V:lance/COD:trois balles/CC:avec adresse', 'CC:Ce soir/S:la fanfare/V:joue/COD:un air joyeux', 'S:Le dompteur/V:parle/COI:à ses lions/CC:dans la cage', 'S:La funambule/V:avance/CC:lentement',
    'CC:Après le spectacle/S:les enfants/V:parlent/COI:au magicien', 'S:Les acrobates/V:préparent/COD:leur numéro/CC:chaque matin', 'CC:Derrière le rideau/S:le clown/V:cherche/COD:son chapeau', 'S:Le public/V:applaudit/COD:les musiciens/CC:pendant dix minutes',
    'CC:Avant de dormir/S:la trapéziste/V:pense/COI:à son prochain saut', 'S:Ce petit singe/V:obéit/COI:à la dresseuse/CC:sans hésiter', 'S:Nina/V:téléphone/COI:à sa cousine/CC:avant le départ', 'S:Le directeur/V:remercie/COD:toute la troupe/CC:avec émotion',
    'CC:Pendant la nuit/S:les roulottes/V:traversent/COD:la ville', 'S:Le magicien/V:découpe/COD:une grande affiche/CC:avec soin', 'CC:Sous le chapiteau/S:les spectateurs/V:profitent/COI:du spectacle', 'S:Nous/V:rêvons/COI:de ce voyage/CC:depuis longtemps',
    'CC:Demain/S:la troupe/V:quittera/COD:notre village', 'CC:Dans les gradins/S:un bébé/V:observe/COD:les lumières'
  ].map(lire);
  function lire(t) { return t.split('/').map(function (x) { var i = x.indexOf(':'); return { r: x.slice(0, i), t: x.slice(i + 1) }; }); }
  var ROLE = { S: 'sujet', COD: 'COD', COI: 'COI', CC: 'complément circonstanciel' }, ROLES = ['S', 'COD', 'COI', 'CC'];
  function groupe(ph, r) { return ph.filter(function (x) { return x.r === r; })[0]; }
  function preposition(t) { return (/^(à|au|aux|de|du)(?= )/.exec(t) || [])[0]; }
  function pourquoiRole(ph, r) {
    var x = groupe(ph, r), G = g(x.t), v = g(groupe(ph, 'V').t);
    if (r === 'S') return 'Qui est-ce qui… ? C’est ' + g(x.t.charAt(0) === 'N' ? x.t : x.t.charAt(0).toLowerCase() + x.t.slice(1)) + '. C’est le sujet du verbe ' + v + '.';
    if (r === 'COD') return G + ' complète le verbe ' + v + ' sans préposition : c’est le complément d’objet direct, le COD.';
    if (r === 'COI') return G + ' complète le verbe ' + v + ' avec la préposition ' + g(preposition(x.t)) + ' : c’est le complément d’objet indirect, le COI.';
    return G + ' : on peut l’enlever ou le déplacer. Il dit quand, où ou comment : c’est un complément circonstanciel.';
  }
  function enPhrase(ph, vif) { return ph.map(function (x) { return { t: x.t, vif: x === vif }; }).reduce(function (o, x, i) { o.push(x); if (!i && ph[0].r === 'CC') o.push({ t: ',', p: true }); return o; }, []).concat([{ t: '.', p: true }]); }
  function texte(ph) { return ph.map(function (x) { return x.t; }).join(' '); }

  /* ───────── attribut, épithète ou COD ───────── */
  // début, mots en couleur, fin, fonction, le nom ou le sujet dont on parle, le verbe
  var ATTRIBUTS = [
    ['Ce lion est', 'très doux', '.', 'A', 'ce lion', 'est'], ['Le clown semble', 'fatigué', '.', 'A', 'le clown', 'semble'], ['Ma sœur deviendra', 'acrobate', '.', 'A', 'ma sœur', 'deviendra'], ['Après la pluie, la piste reste', 'glissante', '.', 'A', 'la piste', 'reste'],
    ['Les billets paraissent', 'chers', '.', 'A', 'les billets', 'paraissent'], ['Mon grand-père était', 'un célèbre dompteur', '.', 'A', 'mon grand-père', 'était'], ['Nina est', 'la meilleure jongleuse', '.', 'A', 'Nina', 'est'],
    ['Un lion', 'féroce', 'garde la cage.', 'E', 'lion'], ['La funambule porte un costume', 'brillant', '.', 'E', 'costume'], ['Une', 'longue', 'échelle mène au trapèze.', 'E', 'échelle'], ['Le', 'vieux', 'clown raconte son histoire.', 'E', 'clown'], ['Nina nourrit un cheval', 'blanc', '.', 'E', 'cheval'], ['Des musiciens', 'joyeux', 'traversent la ville.', 'E', 'musiciens'],
    ['Ce matin, Tom croise', 'un célèbre dompteur', '.', 'O', '', 'croise'], ['Le clown répare', 'son vélo', '.', 'O', '', 'répare'], ['La troupe attend', 'la fin de la pluie', '.', 'O', '', 'attend'], ['Le public admire', 'les acrobates', '.', 'O', '', 'admire'], ['Nina connaît', 'la meilleure jongleuse', '.', 'O', '', 'connaît'],
    ['', 'Le vieux clown', 'raconte son histoire.', 'S', '', 'raconte'], ['Ce soir,', 'la funambule', 'est fatiguée.', 'S', '', 'est'], ['Chaque été,', 'un célèbre dompteur', 'vient au cirque.', 'S', '', 'vient'], ['', 'Ces deux lions', 'paraissent très vieux.', 'S', '', 'paraissent']
  ];
  var FONCTION = { A: 'attribut du sujet', E: 'épithète', O: 'COD', S: 'sujet' };
  function pourquoiAttribut(x) {
    var G = g(x[1]);
    if (x[3] === 'A') return 'Le verbe ' + g(x[5]) + ' relie ' + g(x[4]) + ' et ' + G + '. ' + G + ' dit comment est le sujet, ou ce qu’il est : c’est l’attribut du sujet.';
    if (x[3] === 'E') return G + ' est collé au nom ' + g(x[4]) + ', sans verbe entre les deux : c’est une épithète.';
    if (x[3] === 'O') return 'Le sujet et ' + G + ' sont deux êtres ou deux choses différentes. Le verbe ' + g(x[5]) + ' n’est pas un verbe d’état : c’est le COD.';
    return 'Qui est-ce qui… ? C’est ' + g(x[1].charAt(0).toLowerCase() + x[1].slice(1)) + '. C’est le sujet du verbe ' + g(x[5]) + '.';
  }

  /* ───────── agrandir un nom ───────── */
  var EXPANSIONS = [
    ['Le clown porte un nez', 'rouge', '.', 'E', 'nez'], ['Une', 'petite', 'souris traverse la piste.', 'E', 'souris'], ['Le magicien sort un foulard', 'violet', '.', 'E', 'foulard'], ['Des chevaux', 'magnifiques', 'galopent.', 'E', 'chevaux'], ['Nina monte sur une', 'haute', 'échelle.', 'E', 'échelle'],
    ['La roulotte', 'du directeur', 'est bleue.', 'C', 'roulotte'], ['Tom porte un chapeau', 'de paille', '.', 'C', 'chapeau'], ['Le costume', 'de la trapéziste', 'brille.', 'C', 'costume'], ['Voici une boîte', 'à musique', '.', 'C', 'boîte'], ['Le dompteur ouvre la cage', 'des tigres', '.', 'C', 'cage'],
    ['Le lion', 'qui rugit', 'a faim.', 'R', 'lion'], ['La balle', 'que tu lances', 'est légère.', 'R', 'balle'], ['Le village', 'où nous jouons', 'est petit.', 'R', 'village'], ['L’acrobate', 'dont je parle', 's’appelle Nina.', 'R', 'acrobate'], ['J’aime les clowns', 'qui jonglent', '.', 'R', 'clowns']
  ];
  var EXPANSION = { E: 'épithète', C: 'complément du nom', R: 'proposition relative' };
  function pourquoiExpansion(x) {
    var G = g(x[1]), n = g(x[4]);
    if (x[3] === 'E') return G + ' est un adjectif collé au nom ' + n + ' : c’est une épithète.';
    if (x[3] === 'C') return G + ' précise le nom ' + n + ' avec une préposition : c’est un complément du nom.';
    return G + ' contient un verbe conjugué et commence par ' + g(x[1].split(' ')[0]) + ' : c’est une proposition relative. Elle précise le nom ' + n + '.';
  }

  /* ───────── une ou plusieurs propositions ───────── */
  // la phrase, sa construction, le ou les verbes conjugués, le mot de liaison
  var CONSTRUCTIONS = [
    ['Le clown jongle sur la piste avec trois balles.', 'P', 'jongle'], ['Après la parade, la troupe mange sous le chapiteau.', 'P', 'mange'], ['Le lion et le tigre dorment dans leur cage.', 'P', 'dorment'], ['Ce matin, les musiciens répètent un air joyeux.', 'P', 'répètent'], ['Le magicien sort un lapin et une colombe de son chapeau.', 'P', 'sort'],
    ['La musique démarre, les chevaux entrent.', 'J', 'démarre entrent', ','], ['Le clown trébuche, le public rit.', 'J', 'trébuche rit', ','], ['Il pleut ; la troupe attend.', 'J', 'pleut attend', ';'], ['Le rideau tombe : le spectacle finit.', 'J', 'tombe finit', ':'], ['Nina saute, Tom rattrape sa main.', 'J', 'saute rattrape', ','],
    ['Le clown tombe, mais il se relève.', 'C', 'tombe relève', 'mais'], ['Le lion rugit et les enfants crient.', 'C', 'rugit crient', 'et'], ['Nina répète, car le spectacle approche.', 'C', 'répète approche', 'car'], ['Tu restes ou tu pars.', 'C', 'restes pars', 'ou'], ['Il pleut, donc la parade rentre.', 'C', 'pleut rentre', 'donc'],
    ['Le public applaudit quand la funambule salue.', 'S', 'applaudit salue', 'quand'], ['Je crois que le magicien triche.', 'S', 'crois triche', 'que'], ['Les enfants rient parce que le clown tombe.', 'S', 'rient tombe', 'parce que'], ['La troupe partira si le vent tombe.', 'S', 'partira tombe', 'si'], ['Nina applaudit le chien qui danse.', 'S', 'applaudit danse', 'qui']
  ];
  var CONSTRUIT = { P: 'phrase simple', J: 'juxtaposition', C: 'coordination', S: 'subordination' };
  function pourquoiConstruction(x) {
    var v = x[2].split(' ');
    if (x[1] === 'P') return 'Il y a un seul verbe conjugué, ' + g(v[0]) + ' : c’est une phrase simple.';
    var d = 'Il y a deux verbes conjugués, ' + g(v[0]) + ' et ' + g(v[1]) + '. ';
    if (x[1] === 'J') return d + 'Seul un signe de ponctuation sépare les deux propositions : c’est une juxtaposition.';
    if (x[1] === 'C') return d + g(x[3]) + ' fait partie de « mais, ou, et, donc, or, ni, car » : c’est une coordination.';
    return d + 'La proposition qui commence par ' + g(x[3]) + ' dépend de l’autre : c’est une subordination.';
  }
  function mots(x) { return x[0].slice(0, -1).replace('parce que', 'parce_que').split(' ').map(function (w) { return { t: w.replace('_', ' ').replace(',', ''), apres: /,$/.test(w) ? ',' : '' }; }); }

  function trouver(consigne, x, noms, pourquoi, rng) {        // des mots en couleur, leur nom à trouver
    var o = Object.keys(noms).map(function (k) { return { t: noms[k] }; }), p = [];
    if (x[0]) p.push({ t: x[0] }); p.push({ t: x[1], vif: true }); p.push({ t: x[2], p: x[2] === '.' });
    return { style: 'mots', consigne: consigne, support: { phrase: p, img: dessin(x.slice(0, 3).join(' ')) }, options: o, bonne: rang(o, noms[x[3]]), aide: pourquoi(x), bilan: g(x[1]) + ' : ' + noms[x[3]] + '.' };
  }
  var Q9 = {
    homo: function (it, rng) {
      var x = HOMO[it.s][it.i], o = choix([x[1]].concat(x[3].split(' ').map(function (w) { return w.replace('_', ' '); })), x[1], rng), t = phrase(x[0], x[1], x[2]);
      return { style: 'mots', consigne: 'Quel mot faut-il écrire ?', support: { avant: x[0], apres: x[2], img: dessin(t) }, options: o, bonne: rang(o, x[1]), aide: truc(x), bilan: t };
    },
    futur: function (it, rng) {
      var v = FUTUR[it.v], s = SUJETS[it.s], f = function (p) { return v[1] + FIN_F[p]; }, special = v[1] !== v[0] && v[1] + 'e' !== v[0];
      return conjugue('au futur', v, s, f(s.p), v[2] + FIN_F[s.p], f, special ? 'Au futur, ' + g(v[0]) + ' change de radical : ' + v[1] + '-.' : 'Au futur, on part de l’infinitif : ' + v[1] + '-.', rng);
    },
    imparfait: function (it, rng) {
      var v = IMPARFAIT[it.v], s = SUJETS[it.s], f = function (p) { return imparfait(v, p); }, nous = s.p === 3 || s.p === 4;
      var regle = v[0] === 'être' ? 'À l’imparfait, le radical du verbe être est ét-.'
        : nous && /^(crier|travailler)$/.test(v[0]) ? 'À l’imparfait, on écrit -' + FIN_I[s.p] + ', avec un i, même si on l’entend à peine.'
        : nous && /^(manger|nager)$/.test(v[0]) ? 'Devant un i, le g se lit déjà « j » : pas besoin d’un e.' : nous && /^(lancer|avancer)$/.test(v[0]) ? 'Devant un i, le c se lit déjà « s » : pas besoin de cédille.'
        : /^(manger|nager)$/.test(v[0]) ? 'Devant un a, il faut un e après le g pour garder le son « j ».' : /^(lancer|avancer)$/.test(v[0]) ? 'Devant un a, il faut une cédille pour garder le son « s ».'
        : 'On part de ' + g('nous ' + v[1]) + ', on enlève -ons et on ajoute -' + FIN_I[s.p] + '.';
      return conjugue('à l’imparfait', v, s, f(s.p), fauxImparfait(v, s.p), f, regle, rng);
    },
    pronom: function (it, rng) {
      var x = PRONOMS[it.i], o = choix([x[3]].concat(x[4].split(' ')), x[3], rng);
      return { style: 'mots', consigne: 'Quel pronom remplace les mots en couleur ?', support: { phrase: [{ t: x[0] + ' ' + x[1] }, { t: x[2], vif: true }, { t: '.', p: true }], suite: { avant: x[0], apres: x[1] + '.' }, img: dessin(x.join(' ')) }, options: o, bonne: rang(o, x[3]),
        aide: pourquoiPronom(x), bilan: x[0] + ' ' + x[3] + ' ' + x[1] + '.' };
    },
    fonction: function (it) {
      var ph = GROUPES[it.i], x = groupe(ph, it.r), o = ROLES.map(function (r) { return { t: ROLE[r] }; });
      return { style: 'mots', consigne: 'Quelle est la fonction des mots en couleur ?', support: { phrase: enPhrase(ph, x), img: dessin(texte(ph)) }, options: o, bonne: ROLES.indexOf(it.r), aide: pourquoiRole(ph, it.r), bilan: g(x.t) + ' : ' + ROLE[it.r] + '.' };
    },
    cherche: function (it) {
      var ph = GROUPES[it.i];
      return { forme: 'tuiles', consigne: 'Touche le ' + ROLE[it.r] + '.', support: { img: dessin(texte(ph)) }, options: ph.map(function (x, i) { return { t: x.t, apres: !i && x.r === 'CC' ? ',' : '' }; }), bonne: ph.indexOf(groupe(ph, it.r)),
        aide: pourquoiRole(ph, it.r), bilan: g(groupe(ph, it.r).t) + ' : ' + ROLE[it.r] + '.' };
    },
    participe: function (it, rng) {
      var v = PARTICIPES[it.v], q = QUI[it.q], etre = v[1] === 'être', aux = AUX[v[1]][/p$/.test(q[1]) ? 1 : 0], bon = etre ? accordeP(v[2], q[1]) : v[2], o = choix(formes(v[2]), bon, rng);
      return { style: 'mots', savoir: etre ? 'ppetre' : 'pcompose', consigne: 'Écris bien la fin du participe passé.', support: { avant: q[0] + ' ' + aux, apres: v[3] + '.', note: 'verbe ' + v[0], img: dessin(q[0] + ' ' + v[3]) }, options: o, bonne: rang(o, bon),
        aide: etre ? 'Avec être, le participe s’accorde avec le sujet. ' + g(q[0]) + ' : ' + GN[q[1]] + (q[0] === 'Tom et Nina' ? ', car il y a un garçon' : '') + '. On écrit ' + g(bon) + '.' : 'Avec avoir, le participe ne s’accorde pas avec le sujet. On écrit ' + g(bon) + '.', bilan: q[0] + ' ' + aux + ' ' + bon + ' ' + v[3] + '.' };
    },
    auxiliaire: function (it, rng) {
      var v = PARTICIPES[it.v], q = QUI[it.q], etre = v[1] === 'être', n = /p$/.test(q[1]) ? 1 : 0, bon = AUX[v[1]][n], p = etre ? accordeP(v[2], q[1]) : v[2], o = choix(['est', 'sont', 'a', 'ont'], bon, rng);
      return { style: 'mots', consigne: 'Quel auxiliaire faut-il au passé composé ?', support: { avant: q[0], apres: p + ' ' + v[3] + '.', note: 'verbe ' + v[0], img: dessin(q[0] + ' ' + v[3]) }, options: o, bonne: rang(o, bon),
        aide: 'Le verbe ' + v[0] + ' se conjugue avec ' + v[1] + '. ' + g(q[0]) + ' : ' + (n ? 'plusieurs' : 'un seul sujet') + '. On écrit ' + g(bon + ' ' + p) + '.', bilan: q[0] + ' ' + bon + ' ' + p + ' ' + v[3] + '.' };
    },
    simple: function (it, rng) {
      var v = SIMPLE[it.v], pl = it.n, bon = v[1 + pl], s = v[6 + pl], suite = v[8] + (pl && v[0] === 'être' ? 's' : ''), imp = v[5] + (pl ? 'aient' : 'ait');
      var o = choix([bon, v[2 - pl], v[3 + pl], imp], bon, rng, function (t) {
        if (t === imp) return g(t) + ' est à l’imparfait. Au passé simple, on écrit ' + g(bon) + '.';
        if (t === v[2 - pl]) return g(t) + ' va avec ' + g(pl ? 'il' : 'ils') + '. ' + g(s) + ', c’est ' + (pl ? 'plusieurs' : 'un seul sujet') + ' : on écrit ' + g(bon) + '.';
        return 'Au passé simple, ' + g(v[0]) + ' fait ' + g('il ' + v[1]) + ', ' + g('ils ' + v[2]) + '.' + (pl ? ' Il faut ' : ' Ici, ') + g(bon) + '.';
      });
      return { style: 'mots', consigne: 'Conjugue au passé simple.', support: { avant: s, apres: suite + '.', note: 'verbe ' + v[0], img: dessin(s + ' ' + suite) }, options: o, bonne: rang(o, bon),
        aide: 'Au passé simple : il ' + v[1] + ', ils ' + v[2] + '. On écrit ' + g(bon) + '.', bilan: s + ' ' + bon + ' ' + suite + '.' };
    },
    ordre: function (it, rng) {
      var v = ORDRES[it.v], tu = it.p === 'tu', bon = maj(v[tu ? 1 : 3]), pourquoi;
      pourquoi = v[7] === 'x' ? 'À l’impératif, le verbe ' + v[0] + ' fait : ' + v[1] + ', ' + v[2] + ', ' + v[3] + '.' : tu && v[7] === 'er' ? 'À l’impératif, avec « tu », les verbes en -er ne prennent pas de s.' : tu && v[7] === 'va' ? 'À l’impératif, ' + g('va') + ' s’écrit sans s.' : tu ? 'Comme au présent, « tu » demande un s.'
        : /tes$/.test(v[3]) ? 'Avec « vous », ' + g(v[0]) + ' fait ' + g(v[3]) + ', comme au présent.' : 'Avec « vous », le verbe se termine par -ez.';
      var o = choix([bon, maj(v[2]), maj(v[tu ? 3 : 1]), maj(v[tu ? 4 : 5])], bon, rng, function (t) {
        var x = t.toLowerCase(); if (x === v[2]) return g(t) + ' va avec « nous ». Pour « ' + it.p + ' », on écrit ' + g(bon) + '.';
        if (x === v[tu ? 3 : 1]) return g(t) + ' va avec « ' + (tu ? 'vous' : 'tu') + ' ». Pour « ' + it.p + ' », on écrit ' + g(bon) + '.';
        return pourquoi + ' On écrit ' + g(bon) + '.';
      });
      return { style: 'mots', consigne: tu ? 'Donne cet ordre à un ami, avec « tu ».' : 'Donne cet ordre à toute la troupe, avec « vous ».', support: { avant: '', apres: v[6] + ' !', note: 'verbe ' + v[0] }, options: o, bonne: rang(o, bon),
        aide: pourquoi + ' On écrit ' + g(bon) + '.', bilan: bon + ' ' + v[6] + ' !' };
    },
    attribut: function (it, rng) { return trouver('Quelle est la fonction des mots en couleur ?', ATTRIBUTS[it.i], FONCTION, pourquoiAttribut, rng); },
    expansion: function (it, rng) { return trouver('Les mots en couleur précisent un nom. C’est…', EXPANSIONS[it.i], EXPANSION, pourquoiExpansion, rng); },
    construction: function (it) {
      var x = CONSTRUCTIONS[it.i], o = Object.keys(CONSTRUIT).map(function (k) { return { t: CONSTRUIT[k] }; });
      return { style: 'mots', consigne: 'Comment cette phrase est-elle construite ?', support: { phrase: [{ t: x[0] }], img: dessin(x[0]) }, options: o, bonne: rang(o, CONSTRUIT[x[1]]), aide: pourquoiConstruction(x), bilan: maj(CONSTRUIT[x[1]]) + (x[1] === 'P' ? ' : un seul verbe conjugué.' : ' : deux verbes conjugués.') };
    },
    liaison: function (it) {
      var x = CONSTRUCTIONS[it.i], o = mots(x);
      return { forme: 'tuiles', consigne: 'Touche le mot qui relie les deux propositions.', support: {}, options: o, bonne: rang(o, x[3]), aide: g(x[3]) + ' relie ' + g(x[2].split(' ')[0]) + ' et ' + g(x[2].split(' ')[1]) + '. ' + (x[1] === 'C' ? 'C’est un mot de coordination.' : 'Il ouvre la proposition subordonnée.'),
        bilan: g(x[3]) + (x[1] === 'C' ? ' : coordination.' : ' : subordination.') };
    }
  };

  function tous(k, t, c, garde) { var b = []; t.forEach(function (x, i) { if (!garde || garde(x)) b.push({ k: k, i: i, c: c(x) }); }); return b; }
  var B9 = {
    homo: function () { var b = []; Object.keys(HOMO).forEach(function (s) { HOMO[s].forEach(function (x, i) { b.push({ k: 'homo', s: s, i: i, c: s }); }); }); return b; },
    futur: function () { var b = []; FUTUR.forEach(function (v, i) { SUJETS.forEach(function (s, j) { b.push({ k: 'futur', v: i, s: j, c: 'v' + i }); }); }); return b; },
    imparfait: function () { var b = []; IMPARFAIT.forEach(function (v, i) { SUJETS.forEach(function (s, j) { b.push({ k: 'imparfait', v: i, s: j, c: 'v' + i }); }); }); return b; },
    pronoms: function () { return tous('pronom', PRONOMS, function (x) { return x[3]; }); },
    fonctions: function () { var b = []; GROUPES.forEach(function (ph, i) { ROLES.forEach(function (r) { if (!groupe(ph, r)) return; b.push({ k: 'fonction', i: i, r: r, c: r }); if (r !== 'S') b.push({ k: 'cherche', i: i, r: r, c: 't' + r }); }); }); return b; },
    participe: function () { var b = []; PARTICIPES.forEach(function (v, i) { QUI.forEach(function (q, j) { b.push({ k: 'participe', v: i, q: j, c: v[1] + q[1] }, { k: 'auxiliaire', v: i, q: j, c: 'x' + v[1] }); }); }); return b; },
    simple: function () { var b = []; SIMPLE.forEach(function (v, i) { b.push({ k: 'simple', v: i, n: 0, c: 'v' + i }, { k: 'simple', v: i, n: 1, c: 'v' + i }); }); return b; },
    imperatif: function () { var b = []; ORDRES.forEach(function (v, i) { b.push({ k: 'ordre', v: i, p: 'tu', c: v[7] + 't' }, { k: 'ordre', v: i, p: 'vous', c: v[7] + 'v' }); }); return b; },
    attribut: function () { return tous('attribut', ATTRIBUTS, function (x) { return x[3]; }); },
    expansions: function () { return tous('expansion', EXPANSIONS, function (x) { return x[3]; }); },
    propositions: function () { return tous('construction', CONSTRUCTIONS, function (x) { return x[1]; }).concat(tous('liaison', CONSTRUCTIONS, function (x) { return 'l' + x[1]; }, function (x) { return /[CS]/.test(x[1]); })); }
  };
  function m(id, titre, sous, icone, retenir) { return O.mission(9, id, titre, sous, icone, B9[id], retenir); }
  var M9 = [
    m('homo', 'Mots jumeaux', 'a ou à ? ses ou ces ?', 'a·à', 'Pour choisir entre deux mots qui se ressemblent, on en essaie un autre à la place : « avait » pour « a », « et puis » pour « et ».'),
    m('futur', 'Le futur', 'Je verrai, tu iras', '-rai', 'Au futur, les terminaisons sont toujours -ai, -as, -a, -ons, -ez, -ont. C’est le radical qui peut changer : voir, je verrai.'),
    m('imparfait', 'L’imparfait', 'Nous prenions, il lançait', '-ait', 'À l’imparfait, on part de « nous » au présent : nous prenons, je prenais. Les terminaisons sont -ais, -ais, -ait, -ions, -iez, -aient.'),
    m('pronoms', 'Les pronoms', 'le, lui, leur, y, en', 'lui', 'Un pronom évite de répéter un groupe : je le vois, je lui parle, j’y vais, j’en mange.'),
    m('participe', 'Le passé composé', 'Elle est tombée', '-é -ée', 'Avec être, le participe passé s’accorde avec le sujet : elles sont tombées. Avec avoir, il ne s’accorde pas avec le sujet : elles ont dansé.'),
    m('fonctions', 'Les compléments', 'COD, COI, circonstanciel', 'COD', 'Le COD suit le verbe sans préposition, le COI avec « à » ou « de ». Le complément circonstanciel dit où, quand ou comment.'),
    m('simple', 'Le passé simple', 'Il vit, ils vinrent', 'il fut', 'Le passé simple raconte les histoires : il sauta, ils sautèrent ; il prit, ils prirent ; il courut, ils coururent.'),
    m('imperatif', 'L’impératif', 'Saute ! Sautez !', 'Va !', 'L’impératif donne un ordre ou un conseil, sans sujet. Avec « tu », les verbes en -er n’ont pas de s : saute !'),
    m('attribut', 'L’attribut du sujet', 'Attribut, épithète ou COD ?', 'être', 'L’attribut dit comment est le sujet, avec un verbe comme être, sembler ou devenir. L’épithète est collée à son nom.'),
    m('expansions', 'Agrandir un nom', 'Trois façons de préciser', 'nom +', 'Pour préciser un nom, on ajoute un adjectif épithète, un complément du nom ou une proposition relative.'),
    m('propositions', 'Phrase simple ou complexe', 'Juxtaposer, coordonner', 'et · si', 'Un verbe conjugué, une proposition. Plusieurs propositions peuvent être juxtaposées, coordonnées ou subordonnées.')
  ];
  M9.push(O.spectacle(9, M9.slice(), 'Tu sais conjuguer, accorder, remplacer et reconnaître la fonction de chaque groupe.'));
  D.MISSIONS[9] = M9;
  D.REGLES[9] = { objectif: 6, total: 8, lot: 8 };
  // l'âge où chaque numéro est de saison
  D.AGES = { 4: [4, 4, 4.2, 4.5, 4.8, 5, 5.3, 5.6, 5.9], 7: [6.5, 6.7, 7, 7.3, 7.5, 7.7, 7.9, 8, 8.2, 8.4, 8.8],
    9: [9, 9, 9.4, 9.8, 10, 10.4, 10.7, 10.9, 11.2, 11.4, 11.6, 11.9] };
  Object.keys(Q9).forEach(function (k) { D.Q[k] = Q9[k]; });
})(typeof window !== 'undefined' ? window : this);
