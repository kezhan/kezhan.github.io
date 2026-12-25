// Le cirque des mots, troisième programme (série 9) : homophones, temps, accords du participe, fonctions, voix passive, subjonctif, pronoms relatifs.
// Complète donnees.js (l'objet Cirque) ; verifier.js recalcule chaque réponse de son côté.
(function (racine) {
  'use strict';
  var D = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Cirque, melange = D.melange;
  function g(s) { return '« ' + s + ' »'; }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function min(s) { return s.charAt(0).toLowerCase() + s.slice(1); }
  function voyelle(m) { return /^[aeiouyéèêàâîôûœ]/i.test(m); }
  function colle(av, mot, ap) { return av + (/’$/.test(av) ? '' : ' ') + mot + (/^[.,]/.test(ap) ? '' : ' ') + ap; }
  function accorde(p, x) { return p + (x.charAt(0) === 'f' ? 'e' : '') + (x.charAt(1) === 'p' ? 's' : ''); }
  var ACCORD = { ms: 'masculin singulier', fs: 'féminin singulier', mp: 'masculin pluriel', fp: 'féminin pluriel' };
  // une question à choisir parmi des mots ; les fausses réponses en double ou égales à la bonne sont écartées, et l'on en garde trois
  function choix(rng, consigne, av, bon, faux, ap, aide, note) {
    var f = []; faux.forEach(function (x) { if (x !== bon && f.indexOf(x) < 0) f.push(x); });
    var o = melange([bon].concat(f.slice(0, 3)), rng), dit = colle(av, bon, ap);
    return { style: 'mots', consigne: consigne, support: { avant: av, apres: ap, note: note }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(bon), aide: aide + ' On écrit ' + g(bon) + '.', bilan: dit };
  }

  /* ───────────── homophones ───────────── */
  var FAMILLES = { a: ['a', 'à', 'as'], est: ['et', 'est', 'es'], son: ['son', 'sont', 'sons'], peu: ['peu', 'peut', 'peux'], ces: ['ces', 'ses', 'c’est', 's’est'], la: ['la', 'là', 'l’a'],
    leur: ['leur', 'leurs', 'l’heure'], mes: ['mes', 'mais', 'met'], quel: ['quel', 'quelle', 'quels', 'quelles'], sans: ['sans', 's’en', 'cent'] };
  var HOMOPHONES = [
    ['a', 'Le clown', 'a', 'un nez rouge.', 'On peut dire « avait » : c’est le verbe avoir, avec « il ».'], ['a', 'La fanfare joue', 'à', 'minuit.', 'On ne peut pas dire « avait » : c’est le petit mot « à », avec un accent.'],
    ['a', 'Tu', 'as', 'deux billets.', 'C’est le verbe avoir, avec « tu » : il prend un s.'], ['a', 'Le jongleur pense', 'à', 'son numéro.', 'On ne peut pas dire « avait » : c’est le petit mot « à », avec un accent.'],
    ['est', 'Le lion', 'est', 'très calme.', 'On peut dire « était » : c’est le verbe être, avec « il ».'], ['est', 'Le trapèze monte', 'et', 'redescend.', 'On peut dire « et puis » : ce mot relie deux actions.'],
    ['est', 'Tu', 'es', 'un vrai magicien.', 'C’est le verbe être, avec « tu » : il prend un s.'],
    ['son', 'L’acrobate range', 'son', 'costume.', 'On peut dire « mon costume » : ce mot dit à qui est le costume.'], ['son', 'Les otaries', 'sont', 'dans le bassin.', 'On peut dire « étaient » : c’est le verbe être, avec « elles ».'],
    ['son', 'La trompette fait de drôles de', 'sons', '.', 'C’est un nom au pluriel : les sons que l’on entend.'],
    ['peu', 'Ce jongleur', 'peut', 'lancer six balles.', 'On peut dire « pouvait » : c’est le verbe pouvoir, avec « il ».'], ['peu', 'Je', 'peux', 'voir la piste d’ici.', 'C’est le verbe pouvoir, avec « je » : il prend un x.'],
    ['peu', 'Il reste un', 'peu', 'de barbe à papa.', 'C’est une petite quantité, le contraire de « beaucoup ».'],
    ['ces', 'Je préfère', 'ces', 'ballons-ci.', 'On les montre, avec « -ci » : ce ballon-ci, au pluriel.'], ['ces', 'Connais-tu', 'ces', 'artistes-là ?', 'On les montre, avec « -là » : cet artiste-là, au pluriel.'],
    ['ces', 'Le clown cire', 'ses', 'chaussures.', 'Elles sont à lui : sa chaussure, au pluriel.', 'elles sont à lui'], ['ces', 'Maintenant,', 'c’est', 'le tour des jongleurs.', 'On peut dire « cela est ».'],
    ['ces', 'La funambule', 's’est', 'élancée sur le fil.', 'On peut dire « je me suis élancée » : « me » devient « se ».'],
    ['la', 'Le dompteur ouvre', 'la', 'cage.', 'On peut dire « une cage » : c’est un déterminant.'], ['la', 'Pose cette malle', 'là', ', sous l’escalier.', 'On peut dire « ici » : le mot montre un endroit.'],
    ['la', 'Ce tour, le magicien', 'l’a', 'appris tout seul.', 'On peut dire « l’avait appris » : c’est le verbe avoir.'],
    ['leur', 'Les musiciens accordent', 'leurs', 'instruments.', 'Il y a plusieurs instruments : le déterminant se met au pluriel.'], ['leur', 'Les clowns répètent', 'leur', 'numéro.', 'Il n’y a qu’un numéro : le déterminant reste au singulier.'],
    ['leur', 'Le public', 'leur', 'jette des fleurs.', 'On peut dire « lui jette » : devant un verbe, ce mot ne prend jamais de s.'], ['leur', 'Vite, c’est', 'l’heure', 'du spectacle !', 'On parle du moment : une heure, l’heure.'],
    ['mes', 'Le tigre rugit,', 'mais', 'il est gentil.', 'On peut dire « pourtant ».'], ['mes', 'J’ai prêté', 'mes', 'gants à Tom.', 'On peut dire « tes gants » : ce mot dit à qui sont les gants.'],
    ['mes', 'La danseuse', 'met', 'une robe dorée.', 'On peut dire « mettait » : c’est le verbe mettre.'],
    ['quel', 'Je me demande', 'quel', 'numéro il prépare.', 'Il s’accorde avec « numéro » : masculin singulier.'], ['quel', 'Devine', 'quelle', 'couleur il a choisie.', 'Il s’accorde avec « couleur » : féminin singulier.'],
    ['quel', 'On ne sait pas', 'quels', 'animaux viendront.', 'Il s’accorde avec « animaux » : masculin pluriel.'], ['quel', 'Dis-moi', 'quelles', 'chansons tu aimes.', 'Il s’accorde avec « chansons » : féminin pluriel.'],
    ['sans', 'Le funambule avance', 'sans', 'regarder en bas.', 'C’est le contraire de « avec ».'], ['sans', 'Le spectacle est fini, le public', 's’en', 'va.', 'On peut dire « je m’en vais » : « m’en » devient « s’en ».'],
    ['sans', 'Il y a plus de', 'cent', 'places sous le chapiteau.', 'C’est le nombre 100.']
  ];

  /* ───────────── conjugaison : les radicaux, et les terminaisons ───────────── */
  var FUTUR = ['ai', 'as', 'a', 'ons', 'ez', 'ont'], IMPARFAIT = ['ais', 'ais', 'ait', 'ions', 'iez', 'aient'];
  // radical du futur, radical de l'imparfait, une suite
  var VERBES = { 'être': ['ser', 'ét', 'sur la piste'], avoir: ['aur', 'av', 'un beau costume'], aller: ['ir', 'all', 'au cirque'], faire: ['fer', 'fais', 'des grimaces'], venir: ['viendr', 'ven', 'en roulotte'],
    pouvoir: ['pourr', 'pouv', 'saluer le public'], voir: ['verr', 'voy', 'les acrobates'], prendre: ['prendr', 'pren', 'une photo'], finir: ['finir', 'finiss', 'le numéro'], dire: ['dir', 'dis', 'bonjour'],
    rester: ['rester', 'rest', 'sous le chapiteau'], voler: ['voler', 'vol', 'dans les airs'], jouer: ['jouer', 'jou', 'du tambour'],
    marcher: ['marcher', 'march'], raconter: ['raconter', 'racont'], dormir: ['dormir', 'dorm'], revenir: ['reviendr', 'reven'], rire: ['rir', 'ri'] };
  var CONJUGUES = Object.keys(VERBES).filter(function (v) { return VERBES[v][2]; });
  function forme(v, t, p) { var r = VERBES[v]; return t === 'imparfait' ? r[1] + IMPARFAIT[p] : r[0] + (t === 'futur' ? FUTUR : IMPARFAIT)[p]; }

  /* ───────────── participe passé ───────────── */
  // avant, participe, après, accord attendu ; avec avoir, pas de sujet à accorder
  var AVEC_ETRE = [['La funambule est', 'monté', 'sur le fil.', 'fs', 'la funambule'], ['Les clowns sont', 'tombé', 'dans la sciure.', 'mp', 'les clowns'], ['Les danseuses sont', 'entré', 'en piste.', 'fp', 'les danseuses'],
    ['Le tigre est', 'resté', 'dans sa cage.', 'ms', 'le tigre'], ['Les roulottes sont', 'parti', 'à l’aube.', 'fp', 'les roulottes'], ['La directrice est', 'venu', 'nous saluer.', 'fs', 'la directrice'],
    ['Ma sœur et ma cousine sont', 'allé', 'au cirque.', 'fp', 'ma sœur et ma cousine'], ['Mon frère et ma sœur sont', 'arrivé', 'en retard.', 'mp', 'mon frère et ma sœur'], ['Les lions sont', 'sorti', 'de leur cage.', 'mp', 'les lions']];
  var AVEC_AVOIR = [['La jongleuse a', 'lancé', 'trois balles.'], ['Les clowns ont', 'mangé', 'une tarte.'], ['Les danseuses ont', 'fini', 'leur numéro.'], ['Ma sœur a', 'vendu', 'tous les billets.'], ['Les musiciennes ont', 'joué', 'une marche.']];
  var COD_AVANT = [['Les balles que la jongleuse a', 'lancé', 'sont tombées.', 'fp', 'les balles'], ['La tarte que le clown a', 'mangé', 'était bonne.', 'fs', 'la tarte'], ['Les billets que Tom a', 'vendu', 'étaient rouges.', 'mp', 'les billets'],
    ['Cette chanson, je l’ai', 'chanté', 'hier.', 'fs', 'cette chanson'], ['Ces quilles, nous les avons', 'rangé', 'dans la malle.', 'fp', 'ces quilles'], ['Le lapin que tu as', 'vu', 'est dans le chapeau.', 'ms', 'le lapin'],
    ['Les photos que j’ai', 'regardé', 'sont drôles.', 'fp', 'les photos'], ['Les clowns, le public les a', 'applaudi', 'longtemps.', 'mp', 'les clowns'], ['La robe que Léa a', 'choisi', 'brille.', 'fs', 'la robe']];
  var COD_APRES = [['Léa a', 'préparé', 'des crêpes.', 'des crêpes'], ['Les clowns ont', 'caché', 'les clés.', 'les clés'], ['La jongleuse a', 'perdu', 'ses quilles.', 'ses quilles'], ['Nous avons', 'choisi', 'nos places.', 'nos places']];

  /* ───────────── fonctions dans la phrase ───────────── */
  // S sujet, V verbe, D complément d'objet direct, I indirect, C circonstanciel ; après « : », la question qui le trouve
  var FONCTIONS = { S: 'sujet', D: 'COD', I: 'COI', C: 'complément circonstanciel' };
  var PHRASES = ['S Le jongleur|V lance|D trois balles:quoi|C sur la piste:où', 'C Ce soir,:quand|S la fanfare|V joue|D une marche:quoi', 'S Le clown|V parle|I aux enfants:à qui|C avec douceur:comment', 'S La directrice|V sourit|I au public:à qui',
    'S Le dompteur|V ouvre|D la cage:quoi|C avec prudence:comment', 'S Les acrobates|V pensent|I à leur numéro:à quoi|C toute la nuit:quand', 'S Léa|V envoie|D une lettre:quoi|I à son cousin:à qui', 'C Pendant l’entracte,:quand|S les enfants|V mangent|D des gaufres:quoi',
    'S Le petit chien|V obéit|I à son maître:à qui', 'S La trapéziste|V attrape|D la barre:quoi|C sans trembler:comment', 'S Mon frère|V téléphone|I à ses amis:à qui|C chaque soir:quand', 'C Sous le chapiteau,:où|S le magicien|V cache|D un lapin:quoi'
  ].map(function (p) { return p.split('|').map(function (x) { var y = x.slice(2).split(':'); return { r: x.charAt(0), t: y[0].replace(',', ''), virgule: /,$/.test(y[0]), q: y[1] }; }); });

  /* ───────────── passé simple : verbe, il, ils, imparfait il, ils, deux erreurs courantes, suite ───────────── */
  var PSIMPLE = [['chanter', 'chanta', 'chantèrent', 'chantait', 'chantaient', 'chantit', 'chantirent', 'une chanson'], ['entrer', 'entra', 'entrèrent', 'entrait', 'entraient', 'entrit', 'entrirent', 'en piste'],
    ['faire', 'fit', 'firent', 'faisait', 'faisaient', 'faisa', 'faisèrent', 'une pirouette'], ['prendre', 'prit', 'prirent', 'prenait', 'prenaient', 'prena', 'prenèrent', 'le chapeau'], ['venir', 'vint', 'vinrent', 'venait', 'venaient', 'vena', 'venirent', 'saluer'],
    ['être', 'fut', 'furent', 'était', 'étaient', 'éta', 'étèrent', 'sans voix'], ['avoir', 'eut', 'eurent', 'avait', 'avaient', 'ava', 'avèrent', 'une idée'], ['voir', 'vit', 'virent', 'voyait', 'voyaient', 'voya', 'voyèrent', 'le lion'],
    ['ouvrir', 'ouvrit', 'ouvrirent', 'ouvrait', 'ouvraient', 'ouvra', 'ouvrèrent', 'la malle'], ['sauter', 'sauta', 'sautèrent', 'sautait', 'sautaient', 'sautit', 'sautirent', 'de joie']];
  var QUI = [['Soudain, le clown', 0], ['Alors, les clowns', 1], ['Tout à coup, la jongleuse', 0], ['À minuit, deux acrobates', 1]];

  /* ───────────── avec si : début, verbe, personne, temps, suite ───────────── */
  var SI = [['Si j’avais des ailes, je', 'voler', 0, 'c', 'au-dessus du chapiteau.'], ['S’il pleut demain, nous', 'rester', 3, 'f', 'sous le chapiteau.'], ['Si tu venais un jour, tu', 'voir', 1, 'c', 'les lions.'], ['Si tu viens ce soir, tu', 'voir', 1, 'f', 'les lions.'],
    ['Si j’étais magicien, je', 'faire', 0, 'c', 'disparaître les épinards.'], ['Si le clown tombe, les enfants', 'rire', 5, 'f', 'aux éclats.'], ['Si nous avions un éléphant, il', 'dormir', 2, 'c', 'dans le jardin.'], ['Si vous applaudissez, les artistes', 'revenir', 5, 'f', 'saluer.'],
    ['Si les otaries savaient parler, elles', 'raconter', 5, 'c', 'des blagues.'], ['Si on me prête un vélo, j’', 'aller', 0, 'f', 'à la répétition.'], ['Si j’étais funambule, je', 'marcher', 0, 'c', 'sur un fil.'], ['Si vous étiez clowns, vous', 'avoir', 4, 'c', 'un nez rouge.'],
    ['Si le rideau se lève, la fanfare', 'jouer', 2, 'f', 'une marche.'], ['Si je finis mes devoirs, je', 'pouvoir', 0, 'f', 'aller au cirque.']];

  /* ───────────── voix passive : qui, accord, verbe, participe, quoi, accord, temps ───────────── */
  var PASSIF = [['le clown', 'ms', 'lance', 'lancé', 'la balle', 'fs', 0], ['la fanfare', 'fs', 'réveillera', 'réveillé', 'les lions', 'mp', 1], ['les enfants', 'mp', 'applaudissent', 'applaudi', 'les danseuses', 'fp', 0], ['le dompteur', 'ms', 'ouvrait', 'ouvert', 'la cage', 'fs', 2],
    ['le magicien', 'ms', 'cache', 'caché', 'le lapin', 'ms', 0], ['la directrice', 'fs', 'accueillera', 'accueilli', 'les spectateurs', 'mp', 1], ['les otaries', 'fp', 'portaient', 'porté', 'le ballon', 'ms', 2], ['le petit chien', 'ms', 'poursuit', 'poursuivi', 'les clowns', 'mp', 0],
    ['les jongleuses', 'fp', 'rattrapent', 'rattrapé', 'les quilles', 'fp', 0], ['un tambour', 'ms', 'annoncera', 'annoncé', 'la trapéziste', 'fs', 1]];
  var ETRE = [['est', 'sont'], ['sera', 'seront'], ['était', 'étaient']], TEMPS = ['au présent', 'au futur', 'à l’imparfait'];
  function passive(x, quoi, aq, par, t) { return maj(quoi) + ' ' + ETRE[t][aq.charAt(1) === 'p' ? 1 : 0] + ' ' + accorde(x[3], aq) + ' par ' + par + '.'; }

  /* ───────────── pronoms relatifs ───────────── */
  var RELATIFS = [['Voici le clown', 'qui', 'fait rire les enfants.', 'le clown fait rire'], ['La trapéziste', 'qui', 's’élance n’a pas peur.', 'la trapéziste s’élance'], ['Les otaries', 'qui', 'jouent au ballon sont drôles.', 'les otaries jouent'], ['J’aime la musique', 'qui', 'accompagne les acrobates.', 'la musique accompagne'],
    ['Le lapin', 'que', 'le magicien cache est blanc.', 'le magicien cache le lapin'], ['C’est un tour', 'que', 'j’adore.', 'j’adore ce tour'], ['Le gâteau', 'que', 'tu manges vient de la foire.', 'tu manges le gâteau'], ['Les chansons', 'que', 'nous chantons sont gaies.', 'nous chantons les chansons'],
    ['Le numéro', 'dont', 'je t’ai parlé commence.', 'je t’ai parlé du numéro'], ['Le jongleur', 'dont', 'les balles brillent est mon oncle.', 'les balles du jongleur brillent'], ['L’outil', 'dont', 'il a besoin est dans la malle.', 'il a besoin de cet outil'], ['Le chapeau', 'dont', 'il est fier est immense.', 'il est fier du chapeau'],
    ['La ville', 'où', 'le cirque s’installe est petite.', 'le cirque s’installe dans la ville'], ['Le soir', 'où', 'il a neigé, la salle était vide.', 'il a neigé ce soir-là'], ['La roulotte', 'où', 'dort le clown est bleue.', 'le clown dort dans la roulotte'], ['Le banc', 'où', 'je suis assis est dur.', 'je suis assis sur le banc']];
  var ROLE = { qui: 'Le mot remplacé est le sujet', que: 'Le mot remplacé est le complément d’objet direct', dont: 'Le mot remplacé est introduit par « de »', 'où': 'Le mot remplacé dit le lieu ou le moment' };

  /* ───────────── subjonctif : les six formes, le présent de l'indicatif, le radical du futur, une suite ───────────── */
  var SUBJONCTIF = { 'être': ['sois sois soit soyons soyez soient', 'suis es est sommes êtes sont', 'ser', 'à l’heure'], avoir: ['aie aies ait ayons ayez aient', 'ai as a avons avez ont', 'aur', 'un billet'], aller: ['aille ailles aille allions alliez aillent', 'vais vas va allons allez vont', 'ir', 'en coulisses'],
    faire: ['fasse fasses fasse fassions fassiez fassent', 'fais fais fait faisons faites font', 'fer', 'attention'], venir: ['vienne viennes vienne venions veniez viennent', 'viens viens vient venons venez viennent', 'viendr', 'au spectacle'], pouvoir: ['puisse puisses puisse puissions puissiez puissent', 'peux peux peut pouvons pouvez peuvent', 'pourr', 'entrer'],
    savoir: ['sache saches sache sachions sachiez sachent', 'sais sais sait savons savez savent', 'saur', 'jongler'], prendre: ['prenne prennes prenne prenions preniez prennent', 'prends prends prend prenons prenez prennent', 'prendr', 'une place'] };
  Object.keys(SUBJONCTIF).forEach(function (v) { SUBJONCTIF[v][0] = SUBJONCTIF[v][0].split(' '); SUBJONCTIF[v][1] = SUBJONCTIF[v][1].split(' '); });
  var DEBUTS = ['Il faut', 'On aimerait', 'Il vaut mieux'], PRONOMS = ['que je', 'que tu', 'qu’elle', 'que nous', 'que vous', 'qu’ils'];

  var Q = {
    homophone: function (it, rng) { var h = HOMOPHONES[it.i]; return choix(rng, 'Quel mot s’écrit ici ?', h[1], h[2], melange(FAMILLES[h[0]], rng), h[3], h[4], h[5]); },
    futimp: function (it, rng) {
      var s = D.SUJETS[it.s], v = it.v, p = s.p, bon = forme(v, it.t, p), autre = it.t === 'futur' ? 'imparfait' : 'futur', av = s.t === 'Je' && voyelle(bon) ? 'J’' : s.t, x = melange([0, 1, 2, 3, 4, 5].filter(function (k) { return forme(v, it.t, k) !== bon; }), rng);
      return choix(rng, it.t === 'futur' ? 'Conjugue au futur.' : 'Conjugue à l’imparfait.', av, bon, [forme(v, autre, p), forme(v, it.t, x[0]), forme(v, 'conditionnel', p), forme(v, it.t, x[1])], VERBES[v][2] + '.',
        (s.comme ? g(s.t) + ', c’est comme ' + g(s.comme) + '. ' : '') + (it.t === 'futur' ? 'Au futur' : 'À l’imparfait') + ', le verbe ' + v + ' commence par ' + g(VERBES[v][it.t === 'futur' ? 0 : 1] + '-') + ' et se termine ici par ' + g('-' + (it.t === 'futur' ? FUTUR : IMPARFAIT)[p]) + '.', 'verbe ' + v);
    },
    participe: function (it, rng) {
      var e = it.aux === 'être', x = (e ? AVEC_ETRE : AVEC_AVOIR)[it.i], a = e ? x[3] : 'ms';
      return choix(rng, 'Accorde le participe passé.', x[0], accorde(x[1], a), melange(['ms', 'fs', 'mp', 'fp'], rng).map(function (y) { return accorde(x[1], y); }), x[2],
        e ? 'Avec être, le participe passé s’accorde avec le sujet ' + g(x[4]) + ' : ' + ACCORD[a] + '.' : 'Avec avoir, le participe passé ne s’accorde jamais avec le sujet.');
    },
    fonction: function (it) {
      var ph = PHRASES[it.i], x = ph[it.j], s = '', v = '', o = Object.keys(FONCTIONS), aide; ph.forEach(function (y) { if (y.r === 'S') s = y.t; if (y.r === 'V') v = y.t; });
      aide = x.r === 'S' ? 'Qui est-ce qui ' + v + ' ? Réponse : ' + g(min(x.t)) + '. Ce groupe commande le verbe, c’est le sujet.' : maj(s) + ' ' + v + ' ' + x.q + ' ? Réponse : ' + g(min(x.t)) + '. ' + (x.r === 'D' ? 'Il suit le verbe sans petit mot : c’est le COD, complément d’objet direct.' : x.r === 'I' ? 'Il est relié au verbe par « à » : c’est le COI, complément d’objet indirect.' : 'Il dit ' + x.q + ' cela se passe, et l’on peut le supprimer ou le déplacer : c’est un complément circonstanciel.');
      return { style: 'mots', consigne: 'Quelle est la fonction du groupe en couleur ?', support: { phrase: ph.map(function (y, k) { return [{ t: y.t, vif: k === it.j }].concat(y.virgule ? [{ t: ',', p: true }] : []); }).reduce(function (a, b) { return a.concat(b); }).concat([{ t: '.', p: true }]) },
        options: o.map(function (k) { return { t: FONCTIONS[k] }; }), bonne: o.indexOf(x.r), aide: aide, bilan: g(x.t) + ' : ' + FONCTIONS[x.r] + '.' };
    },
    psimple: function (it, rng) {
      var x = PSIMPLE[it.v], q = QUI[it.q], n = q[1]; return choix(rng, 'Conjugue au passé simple.', q[0], x[1 + n], [x[2 - n], x[3 + n], x[5 + n]], x[7] + '.', 'Au passé simple, le verbe ' + x[0] + ' : il ' + x[1] + ', ils ' + x[2] + '.', 'verbe ' + x[0]);
    },
    si: function (it, rng) {
      var x = SI[it.i], c = x[3] === 'c', f = forme(x[1], 'futur', x[2]), k = forme(x[1], 'conditionnel', x[2]);
      return choix(rng, 'Choisis la bonne forme.', x[0], c ? k : f, [c ? f : k, forme(x[1], 'imparfait', x[2]), forme(x[1], 'conditionnel', x[2] === 2 ? 1 : 2)], x[4], c ? 'Après « si », le verbe est à l’imparfait : on imagine. L’autre verbe se met au conditionnel.' : 'Après « si », le verbe est au présent : cela peut vraiment arriver. L’autre verbe se met au futur.', 'verbe ' + x[1]);
    },
    passif: function (it, rng) {
      var x = PASSIF[it.i], t = x[6], bon = passive(x, x[4], x[5], x[0], t), o = melange([bon, passive(x, x[0], x[1], x[4], t), passive(x, x[4], x[5], x[0], (t + 1) % 3), maj(x[4]) + ' ' + (x[5].charAt(1) === 'p' ? 'ont' : 'a') + ' ' + x[3] + ' ' + x[0] + '.'], rng);
      return { style: 'phrases', consigne: 'Quelle phrase dit la même chose, au passif ?', support: { phrase: [{ t: maj(x[0]) + ' ' + x[2] + ' ' + x[4] + '.' }] }, options: o.map(function (y) { return { t: y }; }), bonne: o.indexOf(bon),
        aide: 'Au passif, ' + g(x[4]) + ' devient le sujet, et celui qui agit vient après « par ». Le verbe être reste ' + TEMPS[t] + ', comme ' + g(x[2]) + '. ' + bon, bilan: bon };
    },
    relatif: function (it, rng) { var x = RELATIFS[it.i]; return choix(rng, 'Quel mot relie les deux parties ?', x[0], x[1], melange(Object.keys(ROLE), rng), x[2], ROLE[x[1]] + ' : ' + x[3] + '.'); },
    subjonctif: function (it, rng) {
      var x = SUBJONCTIF[it.v], p = it.p, bon = x[0][p], av = DEBUTS[it.d] + ' ' + (p === 0 && voyelle(bon) ? 'que j’' : PRONOMS[p]), autres = melange(x[0], rng);
      return choix(rng, 'Conjugue au subjonctif.', av, bon, [x[1][p], x[2] + FUTUR[p]].concat(autres), x[3] + '.', 'Après « ' + min(DEBUTS[it.d]) + ' que », le verbe se met au subjonctif : que je ' + x[0][0] + ', que nous ' + x[0][3] + ', qu’ils ' + x[0][5] + '.', 'verbe ' + it.v);
    },
    codavant: function (it, rng) {
      var av = !it.apres, x = (av ? COD_AVANT : COD_APRES)[it.i], a = av ? x[3] : 'ms';
      return choix(rng, 'Accorde le participe passé.', x[0], accorde(x[1], a), melange(['ms', 'fs', 'mp', 'fp'], rng).map(function (y) { return accorde(x[1], y); }), x[2],
        av ? 'Avec avoir, on cherche le COD : ' + g(x[4]) + '. Il est placé avant le verbe, donc le participe s’accorde avec lui : ' + ACCORD[a] + '.' : 'Avec avoir, on cherche le COD : ' + g(x[3]) + '. Il est placé après le verbe, donc le participe ne s’accorde pas.');
    }
  };
  // « que je aie » n'existe pas : le rappel de la règle s'élide aussi
  var brut = Q.subjonctif; Q.subjonctif = function (it, rng) { var q = brut(it, rng); q.aide = q.aide.replace(/que je ([aeiou])/, 'que j’$1'); return q; };

  function serie(k, liste, c) { return function () { return liste.map(function (x, i) { return { k: k, i: i, c: c(x, i) }; }); }; }
  var B = {
    homophones: serie('homophone', HOMOPHONES, function (x) { return x[0]; }),
    futimp: function () { var b = []; D.SUJETS.forEach(function (s, i) { CONJUGUES.forEach(function (v) { ['futur', 'imparfait'].forEach(function (t) { b.push({ k: 'futimp', s: i, v: v, t: t, c: t + s.p }); }); }); }); return b; },
    participe: function () { return AVEC_ETRE.map(function (x, i) { return { k: 'participe', aux: 'être', i: i, c: x[3] }; }).concat(AVEC_AVOIR.map(function (x, i) { return { k: 'participe', aux: 'avoir', i: i, c: i % 2 ? 'a' : 'b' }; })); },
    fonctions: function () { var b = []; PHRASES.forEach(function (p, i) { p.forEach(function (x, j) { if (x.r !== 'V') b.push({ k: 'fonction', i: i, j: j, c: x.r }); }); }); return b; },
    psimple: function () { var b = []; PSIMPLE.forEach(function (x, v) { QUI.forEach(function (q, i) { b.push({ k: 'psimple', v: v, q: i, c: 'v' + v }); }); }); return b; },
    si: serie('si', SI, function (x) { return x[3]; }), passif: serie('passif', PASSIF, function (x) { return 't' + x[6]; }), relatifs: serie('relatif', RELATIFS, function (x) { return x[1]; }),
    subjonctif: function () { var b = []; Object.keys(SUBJONCTIF).forEach(function (v) { for (var p = 0; p < 6; p++) if (!(v === 'aller' && !p)) DEBUTS.forEach(function (x, d) { b.push({ k: 'subjonctif', v: v, p: p, d: d, c: v }); }); }); return b; },
    codavant: function () { return COD_AVANT.map(function (x, i) { return { k: 'codavant', i: i, c: x[3] }; }).concat(COD_APRES.map(function (x, i) { return { k: 'codavant', apres: 1, i: i, c: 'a' }; })); }
  };
  var m = D.mission, M9 = [
    m(9, 'homophones', 'Les jumeaux', 'a, à, ces, ses, c’est…', 'a·à', B.homophones, 'Pour choisir entre deux mots qui se prononcent pareil, on essaie de les remplacer : « a » par « avait », « est » par « était », « leur » par « lui ».'),
    m(9, 'futimp', 'Futur et imparfait', 'Il sera, il était', '-rai', B.futimp, 'Au futur : -rai, -ras, -ra, -rons, -rez, -ront. À l’imparfait : -ais, -ais, -ait, -ions, -iez, -aient.'),
    m(9, 'participe', 'Le participe passé', 'Avec être, avec avoir', '-é', B.participe, 'Avec être, le participe passé s’accorde avec le sujet. Avec avoir, il ne s’accorde jamais avec le sujet.'),
    m(9, 'fonctions', 'Les fonctions', 'Sujet, COD, COI, circonstanciel', 'COD', B.fonctions, 'Le COD répond à « qui ? » ou « quoi ? », le COI à « à qui ? » ou « à quoi ? ». Le complément circonstanciel dit où, quand ou comment.'),
    m(9, 'psimple', 'Le passé simple', 'Il chanta, ils firent', '-a', B.psimple, 'Le passé simple raconte les actions d’une histoire : il chanta, ils chantèrent ; il fit, ils firent ; il vint, ils vinrent.'),
    m(9, 'si', 'Avec des si', 'Futur ou conditionnel', 'si', B.si, 'Si + présent, puis futur : si tu viens, tu verras. Si + imparfait, puis conditionnel : si tu venais, tu verrais.'),
    m(9, 'passif', 'Le passif', 'La balle est lancée par…', 'par', B.passif, 'Au passif, celui qui agit vient après « par ». Le verbe être garde le temps de la phrase, et le participe s’accorde avec le nouveau sujet.'),
    m(9, 'relatifs', 'Qui, que, dont, où', 'Relier deux phrases', 'dont', B.relatifs, '« Qui » remplace le sujet, « que » le COD, « dont » un mot introduit par « de », « où » un lieu ou un moment.'),
    m(9, 'subjonctif', 'Le subjonctif', 'Il faut que tu sois…', 'que', B.subjonctif, 'Après « il faut que », le verbe est au subjonctif : que je sois, que tu aies, qu’il fasse, que nous allions.'),
    m(9, 'codavant', 'Le COD voyageur', 'Les balles qu’il a lancées', '-es', B.codavant, 'Avec avoir, le participe passé s’accorde avec le COD seulement si le COD est placé avant le verbe.')
  ];
  M9.push(D.spectacle(9, M9.slice(), 'Tu sais accorder les participes, trouver les fonctions et conjuguer au passé simple, au conditionnel et au subjonctif.'));
  D.MISSIONS[9] = M9; D.REGLES[9] = { objectif: 6, total: 8, lot: 8 }; Object.keys(Q).forEach(function (k) { D.Q[k] = Q[k]; });
  if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
