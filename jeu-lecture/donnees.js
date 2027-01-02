// La fabrique des syllabes : toutes les données de lecture, et la fabrication des exercices à partir de ces réserves.
// Aucun affichage ici : le même fichier sert au jeu (window.Lecture) et à « node verifier.js ».
// Dans les textes, [m] désigne un son : la voix dit « meu », l'écran écrit « mmm ».
(function (racine) {
  'use strict';

  /* ───────── les images : mot, mot avec son article, syllabes écrites, premier son, nombre de syllabes qu'on entend
     (0 : on ne s'en sert pas pour compter, parce que le e final ou une diérèse fait hésiter : « lu-ne » ou « lune » ?) ───────── */
  var IMAGES = {
    ananas: ['ananas', 'l’ananas', 'a-na-nas', 'a', 3], avion: ['avion', 'l’avion', 'a-vion', 'a', 0], arbre: ['arbre', 'l’arbre', 'ar-bre', 'a', 0],
    ile: ['île', 'l’île', 'î-le', 'i', 0], igloo: ['igloo', 'l’igloo', 'i-gloo', 'i', 2],
    orange: ['orange', 'l’orange', 'o-ran-ge', 'o', 0], os: ['os', 'l’os', 'os', 'o', 1], usine: ['usine', 'l’usine', 'u-si-ne', 'u', 0],
    etoile: ['étoile', 'l’étoile', 'é-toi-le', 'é', 0], elephant: ['éléphant', 'l’éléphant', 'é-lé-phant', 'é', 3], epee: ['épée', 'l’épée', 'é-pée', 'é', 2],
    moto: ['moto', 'la moto', 'mo-to', 'm', 2], mouton: ['mouton', 'le mouton', 'mou-ton', 'm', 2], maison: ['maison', 'la maison', 'mai-son', 'm', 2], main: ['main', 'la main', 'main', 'm', 1],
    lapin: ['lapin', 'le lapin', 'la-pin', 'l', 2], lune: ['lune', 'la lune', 'lu-ne', 'l', 0], lit: ['lit', 'le lit', 'lit', 'l', 1], lama: ['lama', 'le lama', 'la-ma', 'l', 2],
    souris: ['souris', 'la souris', 'sou-ris', 's', 2], sac: ['sac', 'le sac', 'sac', 's', 1], soleil: ['soleil', 'le soleil', 'so-leil', 's', 2],
    robot: ['robot', 'le robot', 'ro-bot', 'r', 2], roi: ['roi', 'le roi', 'roi', 'r', 1], radis: ['radis', 'le radis', 'ra-dis', 'r', 2],
    pomme: ['pomme', 'la pomme', 'pom-me', 'p', 0], pont: ['pont', 'le pont', 'pont', 'p', 1], papillon: ['papillon', 'le papillon', 'pa-pi-llon', 'p', 3], pantalon: ['pantalon', 'le pantalon', 'pan-ta-lon', 'p', 3],
    tortue: ['tortue', 'la tortue', 'tor-tue', 't', 2], table: ['table', 'la table', 'ta-ble', 't', 0], tomate: ['tomate', 'la tomate', 'to-ma-te', 't', 0], train: ['train', 'le train', 'train', 't', 1],
    fleur: ['fleur', 'la fleur', 'fleur', 'f', 1], fusee: ['fusée', 'la fusée', 'fu-sée', 'f', 2],
    velo: ['vélo', 'le vélo', 'vé-lo', 'v', 2], vache: ['vache', 'la vache', 'va-che', 'v', 0],
    bateau: ['bateau', 'le bateau', 'ba-teau', 'b', 2], ballon: ['ballon', 'le ballon', 'bal-lon', 'b', 2],
    nid: ['nid', 'le nid', 'nid', 'n', 1], nuage: ['nuage', 'le nuage', 'nu-a-ge', 'n', 0],
    chat: ['chat', 'le chat', 'chat', 'ch', 1], chapeau: ['chapeau', 'le chapeau', 'cha-peau', 'ch', 2],
    canard: ['canard', 'le canard', 'ca-nard', 'c', 2], gateau: ['gâteau', 'le gâteau', 'gâ-teau', 'g', 2], domino: ['domino', 'le domino', 'do-mi-no', 'd', 3]
  };
  var NOMS = Object.keys(IMAGES);
  function mot(n) { return IMAGES[n][0]; }
  function leMot(n) { return IMAGES[n][1]; }
  function syll(n) { return IMAGES[n][2].split('-'); }
  function sonDe(n) { return IMAGES[n][3]; }

  /* ───────── les sons : ce que dit la voix, ce qu'on écrit à l'écran, l'image qui commence par ce son ───────── */
  var SONS = {
    a: ['a', 'a', 'ananas'], i: ['i', 'i', 'ile'], o: ['o', 'o', 'orange'], u: ['u', 'u', 'usine'], 'é': ['é', 'é', 'etoile'],
    m: ['meu', 'mmm', 'moto'], l: ['leu', 'lll', 'lune'], s: ['seu', 'sss', 'soleil'], r: ['reu', 'rrr', 'robot'],
    p: ['peu', 'p', 'pomme'], t: ['teu', 't', 'tortue'], f: ['feu', 'fff', 'fleur'], v: ['veu', 'vvv', 'vache'], b: ['beu', 'b', 'bateau'], n: ['neu', 'nnn', 'nid'],
    ch: ['cheu', 'ch', 'chat'], c: ['keu', 'k', 'canard'], g: ['gueu', 'g', 'gateau'], d: ['deu', 'd', 'domino'],
    z: ['zeu', 'zzz'], ou: ['ou', 'ou'], on: ['on', 'on'], oi: ['oua', 'oi'], an: ['an', 'an'], en: ['an', 'an'], 'in': ['hein', 'in'],
    gn: ['gneu', 'gn'], ill: ['yeu', 'ill'], ph: ['feu', 'f'], eau: ['eau', 'o'], au: ['eau', 'o'], ai: ['haie', 'è'], ei: ['haie', 'è'],
    am: ['an', 'an'], om: ['on', 'on'], im: ['hein', 'in'], em: ['an', 'an']
  };
  var VOYELLES = ['a', 'i', 'o', 'u', 'é'], CONSONNES = ['m', 'l', 's', 'r', 'p', 't', 'f', 'v', 'b', 'n'];
  // quelques syllabes que la voix lirait de travers quand elles sont seules
  var PRONONCE = { bot: 'beau', teau: 'tôt', 'sée': 'zé', mai: 'mè', son: 'zon', ris: 'ri', dis: 'di', nard: 'nar', pin: 'pain', 'gâ': 'ga', lo: 'l’eau', mo: 'mot', nas: 'nasse',
    phant: 'fan', llon: 'yon', lon: 'long', bal: 'ba', cham: 'chan', net: 'nè', gloo: 'glou', 'pée': 'pé', tue: 'tu', leil: 'leille', os: 'osse', sac: 'sac', lat: 'la', pho: 'faux', con: 'con', re: 'reu', te: 'teu', ne: 'neu', me: 'meu', che: 'cheu', ge: 'jeu', ble: 'bleu', rot: 'ro', ve: 'veu' };
  function prononce(s) { return PRONONCE[s] || s; }
  function acc(s) { return '{' + s + '}'; }   // {lo} : une syllabe, dite « l'eau » par la voix et écrite « lo » à l'écran
  function parle(t) { return String(t).replace(/\{([^}]+)\}/g, function (m, x) { return prononce(x); }).replace(/\[([a-zé]+)\]/g, function (m, s) { return SONS[s] ? SONS[s][0] : s; }).replace(/[«»]/g, ''); }
  function affiche(t) { return String(t).replace(/\{([^}]+)\}/g, '$1').replace(/\[([a-zé]+)\]/g, function (m, s) { return '« ' + (SONS[s] ? SONS[s][1] : s) + ' »'; }); }

  /* ───────── outils de tirage ───────── */
  function melange(l, h) { var a = l.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = Math.floor(h() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function pioche(l, n, h) { return melange(l, h).slice(0, n); }
  function sans(l, x) { return l.filter(function (y) { return y !== x; }); }
  function options(bon, faux, genre, h) {
    return melange([{ k: genre, v: bon, ok: true }].concat(faux.map(function (f) { return { k: genre, v: f, ok: false }; })), h);
  }
  function maj(s) { return s.toUpperCase(); }

  /* ═════════════════════════ 4 ANS ═════════════════════════ */
  function lettres(cibles, autres) {   // un son, trois lettres : chaque lettre revient avec plusieurs mots, en minuscule puis en majuscule
    return function (h) {
      var out = [];
      cibles.forEach(function (c) {
        NOMS.filter(function (n) { return sonDe(n) === c; }).slice(0, 3).forEach(function (ex) {
          ['min', 'maj'].forEach(function (casse) {
            var f = casse === 'maj' ? maj : function (x) { return x; };
            out.push({ id: 'lettre-' + c + '-' + ex + '-' + casse, k: 'choix', court: 'Écoute, puis touche la lettre.',
              dit: 'Trouve la lettre qui fait [' + c + '], comme au début du mot : ' + mot(ex) + '.',
              montre: { son: c, image: ex, legende: mot(ex) }, options: options(f(c), pioche(sans(autres, c), 2, h).map(f), 'lettre', h),
              aide: function (v) { var x = v.toLowerCase(); return 'Ça, c’est la lettre qui fait [' + x + '], comme dans ' + mot(SONS[x][2]) + '. On cherche [' + c + '], comme dans ' + mot(ex) + '.'; },
              fin: { texte: f(c), image: ex, legende: mot(ex), dit: '[' + c + '], comme ' + mot(ex) + ' !' } });
          });
        });
      });
      return out;
    };
  }
  function debuts(h) {   // un son de voyelle, trois dessins
    return NOMS.filter(function (n) { return VOYELLES.indexOf(sonDe(n)) >= 0; }).map(function (n) {
      var s = sonDe(n), faux = [], o;
      melange(NOMS.filter(function (x) { return sonDe(x) !== s; }), h).forEach(function (x) { if (faux.length < 2 && !faux.some(function (y) { return sonDe(y) === sonDe(x); })) faux.push(x); });
      o = options(n, faux, 'image', h);
      return { id: 'debut-' + n, k: 'choix', court: 'Quel dessin commence par ' + affiche('[' + s + ']') + ' ?',
        dit: 'Quel dessin commence par [' + s + '] ? ' + o.map(function (x) { return mot(x.v); }).join(', ') + '.',
        montre: { son: s }, options: o,
        aide: function (v) { return 'Ça, c’est ' + leMot(v) + '. ' + maj(mot(v).charAt(0)) + mot(v).slice(1) + ' commence par [' + sonDe(v) + ']. On cherche un mot qui commence par [' + s + '].'; },
        fin: { image: n, legende: mot(n), dit: maj(mot(n).charAt(0)) + mot(n).slice(1) + ' commence par [' + s + '] !' } };
    });
  }
  var ALPHABET = VOYELLES.concat(CONSONNES);
  function initiales(h) {   // un dessin, trois lettres
    return NOMS.filter(function (n) { return ALPHABET.indexOf(sonDe(n)) >= 0 && mot(n).charAt(0) === sonDe(n); }).map(function (n) {   // pas « île » : sa première lettre porte un chapeau
      var s = sonDe(n);
      return { id: 'initiale-' + n, k: 'choix', court: 'Par quelle lettre ça commence ?',
        dit: 'Par quelle lettre commence le mot : ' + mot(n) + ' ?',
        montre: { image: n, legende: mot(n) }, options: options(s, pioche(sans(ALPHABET, s), 2, h), 'lettre', h),
        aide: function (v) { return 'Cette lettre fait [' + v + '], comme dans ' + mot(SONS[v][2]) + '. Écoute bien le début du mot ' + mot(n) + ' : [' + s + ']… ' + mot(n) + '.'; },
        fin: { image: n, legende: mot(n), dit: maj(mot(n).charAt(0)) + mot(n).slice(1) + ' commence par la lettre ' + s + '.' } };
    });
  }
  function compter() {
    return NOMS.filter(function (n) { return IMAGES[n][4] > 0; }).map(function (n) {
      var s = syll(n), dites = s.map(acc).join(', ');
      return { id: 'compte-' + n, k: 'compte', groupe: IMAGES[n][4], court: 'Tape une fois pour chaque syllabe.', dit: 'Tape une fois pour chaque syllabe de : ' + mot(n) + '.',
        montre: { image: n, legende: mot(n) }, n: IMAGES[n][4], syllabes: s,
        aide: function () { return 'Écoute et tape avec moi : ' + dites + '. Ça fait ' + ['', 'un', 'deux', 'trois', 'quatre'][s.length] + (s.length > 1 ? ' coups.' : ' coup.'); },
        fin: { image: n, syllabes: s, dit: dites + '. ' + (s.length > 1 ? ['', '', 'Deux', 'Trois', 'Quatre'][s.length] + ' syllabes !' : 'Une seule syllabe !') } };
    });
  }
  var SYLLABES = ['ma', 'mi', 'mo', 'mu', 'mé', 'la', 'li', 'lo', 'lu', 'lé', 'sa', 'so', 'su', 'ra', 'ri', 'ro', 'ru', 'pa', 'pi', 'po', 'pu',
    'ta', 'to', 'tu', 'té', 'fa', 'fi', 'fo', 'fu', 'va', 'vi', 'vo', 'bi', 'bo', 'bu', 'bé', 'na', 'ni', 'no', 'nu'];
  function souder(h) {
    return SYLLABES.map(function (sy) {
      var c = sy.charAt(0), v = sy.charAt(1), c2 = pioche(sans(CONSONNES, c), 1, h)[0], v2 = pioche(sans(VOYELLES, v), 1, h)[0];
      return { id: 'soude-' + sy, k: 'assemble', court: 'Soude deux lettres pour faire « ' + sy + ' ».', dit: 'Soude deux lettres pour fabriquer : ' + acc(sy) + '.',
        montre: { ecoute: acc(sy), cible: sy }, tuiles: melange([c, v, c2, v2], h), solution: [c, v], genre: 'lettre',
        aide: function (essai, rang) {
          if (essai > 1) return rang === 0 ? 'La première caisse, c’est la lettre qui fait [' + c + '], comme dans ' + mot(SONS[c][2]) + '. Pose-la d’abord.' : 'Après [' + c + '], il faut la lettre qui fait [' + v + '], comme dans ' + mot(SONS[v][2]) + '.';
          return 'On entend d’abord [' + c + '], puis [' + v + ']. [' + c + ']… [' + v + ']… ' + acc(sy) + '.';
        },
        fin: { texte: sy, dit: '[' + c + '] et [' + v + '], ça fait ' + acc(sy) + ' !' } };
    });
  }
  function lireSyllabe(h) {
    return SYLLABES.map(function (sy) {
      var c = sy.charAt(0), v = sy.charAt(1);
      var a = pioche(SYLLABES.filter(function (x) { return x.charAt(0) === c && x !== sy; }), 1, h)[0];
      var b = pioche(SYLLABES.filter(function (x) { return x.charAt(1) === v && x !== sy; }), 1, h)[0];
      return { id: 'syllabe-' + sy, k: 'choix', court: 'Écoute, puis touche la bonne syllabe.', dit: 'Où est écrit : ' + acc(sy) + ' ?',
        montre: { ecoute: acc(sy), cible: sy }, options: options(sy, [a, b], 'syll', h),
        aide: function (x) { return 'Là, c’est écrit ' + acc(x) + ' : [' + x.charAt(0) + '] et [' + x.charAt(1) + ']. On cherche ' + acc(sy) + ' : [' + c + '] et [' + v + '].'; },
        fin: { texte: sy, dit: '[' + c + '] et [' + v + '] : ' + acc(sy) + ' !' } };
    });
  }
  var ATTAQUES = { moto: 'mo', lama: 'la', lapin: 'la', radis: 'ra', robot: 'ro', velo: 'vé', fusee: 'fu', bateau: 'ba', papillon: 'pa', tomate: 'to', lune: 'lu', table: 'ta', vache: 'va', nuage: 'nu' };
  function attaques(h) {
    return Object.keys(ATTAQUES).map(function (n) {
      var sy = ATTAQUES[n], c = sy.charAt(0), v = sy.charAt(1);
      var a = c + pioche(sans(VOYELLES, v), 1, h)[0], b = pioche(sans(CONSONNES, c), 1, h)[0] + v;
      return { id: 'attaque-' + n, k: 'choix', court: 'Par quelle syllabe ça commence ?', dit: 'Par quelle syllabe commence le mot : ' + mot(n) + ' ?',
        montre: { image: n, legende: mot(n) }, options: options(sy, [a, b], 'syll', h),
        aide: function (x) { return 'Là, c’est écrit ' + acc(x) + '. Écoute le début du mot ' + mot(n) + ' : ' + syll(n).map(acc).join('… ') + '. On entend [' + c + '] et [' + v + '].'; },
        fin: { image: n, syllabes: syll(n), fort: 0, dit: maj(mot(n).charAt(0)) + mot(n).slice(1) + ' commence par ' + acc(sy) + '.' } };
    });
  }
  // un mot de deux syllabes et une syllabe en trop (aucun autre mot ne se forme avec ces trois caisses : voir verifier.js)
  var MOTS2 = { moto: 'la', lama: 'ro', robot: 'li', radis: 'mo', lapin: 'to', fusee: 'lo', bateau: 'mi', mouton: 'li', souris: 'to', canard: 'ro', gateau: 'mi' };
  function mots2(h) {
    return Object.keys(MOTS2).map(function (n) {
      var s = syll(n);
      return { id: 'mot2-' + n, k: 'assemble', court: 'Fabrique le mot avec deux syllabes.', dit: 'Fabrique le mot : ' + mot(n) + '. Attention, il y a une syllabe en trop.',
        montre: { image: n, legende: mot(n) }, tuiles: melange(s.concat([MOTS2[n]]), h), solution: s, genre: 'syll',
        aide: function (essai, rang) {
          if (essai > 1) return rang === 0 ? 'Le mot ' + mot(n) + ' commence par ' + acc(s[0]) + '. Cherche la caisse qui commence par la lettre ' + s[0].charAt(0) + '.' : 'Après ' + acc(s[0]) + ', on entend ' + acc(s[1]) + '. Cherche la caisse qui commence par la lettre ' + s[1].charAt(0) + '.';
          return 'Écoute bien : ' + s.map(acc).join('… ') + '. D’abord ' + acc(s[0]) + ', ensuite ' + acc(s[1]) + '.';
        },
        fin: { image: n, syllabes: s, dit: s.map(acc).join(', ') + ' : ' + mot(n) + ' !' } };
    });
  }
  function melee(sources, n) { return function (h) { var out = []; sources.forEach(function (f) { out = out.concat(pioche(f(h), n, h)); }); return out; }; }

  /* ═════════════════════════ 7 ANS ═════════════════════════ */
  // un mot à trou : [mot, graphie qui manque, autres graphies proposées, indice, image]. Le trou est la première occurrence de la graphie, sauf si « @n » la désigne.
  // un mot connu pour chaque écriture : l'aide dit quel son font les lettres que l'enfant vient de choisir
  var COMME = { ou: 'loup', on: 'pont', oi: 'roi', eu: 'feu', ai: 'lait', ei: 'neige', an: 'maman', en: 'dent', 'in': 'lapin', eau: 'bateau', au: 'jaune',
    ch: 'chat', gn: 'montagne', ill: 'papillon', ph: 'photo', qu: 'quatre', v: 'vélo', am: 'lampe', om: 'pompier', im: 'timbre', em: 'novembre' };
  function trous(prefixe, liste, regle) {
    return function (h) {
      return liste.map(function (d) {
        var m = d[0], rep = d[1], pos = d[5] !== undefined ? d[5] : m.indexOf(rep), avant = m.slice(0, pos), apres = m.slice(pos + rep.length);
        var suivante = apres.charAt(0);
        return { id: prefixe + '-' + m, k: 'choix', court: 'Quelles lettres manquent ?', dit: 'Complète le mot : ' + m + '.', ecrit: 'Quelles lettres manquent ? Lis l’indice sous le mot.',
          montre: { trou: [avant, apres], indice: d[3], image: d[4] || '' }, options: options(rep, d[2], 'syll', h), mot: m, rep: rep, faux: d[2].map(function (f) { return avant + f + apres; }),
          aide: function (v) {
            var lu = 'Ici, on lirait « ' + avant + v + apres + ' » : ce mot n’existe pas. ';
            if (regle && v.charAt(0) === rep.charAt(0)) {   // la bonne voyelle, mais n au lieu de m (ou l'inverse)
              return /m$/.test(rep) ? 'Regarde la lettre d’après : « ' + suivante + ' ». Devant m, b ou p, on écrit m à la place de n.'
                : 'Regarde la lettre d’après : « ' + suivante + ' ». Ce n’est ni m, ni b, ni p : on garde le n.';
            }
            return (COMME[v] ? '« ' + v + ' » fait le son qu’on entend dans « ' + COMME[v] + ' ». ' : '') + lu + 'Redis le mot tout doucement, et écoute le son qui manque.';
          },
          fin: { mot: [avant, rep, apres], image: d[4] || '', dit: m + (regle ? (/m$/.test(rep) ? '. Devant « ' + suivante + ' », on écrit m.' : '. Devant « ' + suivante + ' », on garde n.') : '. On écrit « ' + rep + ' » : ' + rep.split('').join(', ') + '.') } };
      });
    };
  }
  var OU_ON_OI = [
    ['mouton', 'ou', ['on', 'oi', 'eu'], 'Il donne de la laine.', 'mouton'], ['loup', 'ou', ['on', 'oi', 'eu'], 'Il hurle dans la forêt.'], ['souris', 'ou', ['on', 'oi', 'eu'], 'Elle aime le fromage.', 'souris'],
    ['genou', 'ou', ['on', 'oi', 'eu'], 'Il plie la jambe.'], ['bouton', 'ou', ['on', 'oi', 'eu'], 'Il ferme la chemise.'], ['hibou', 'ou', ['on', 'oi', 'eu'], 'Il vit la nuit.'],
    ['pont', 'on', ['ou', 'oi', 'ai'], 'Il passe au-dessus de la rivière.', 'pont'], ['ballon', 'on', ['ou', 'oi', 'eu'], 'Il rebondit.', 'ballon'], ['cochon', 'on', ['ou', 'oi', 'eu'], 'Il est rose et il grogne.'],
    ['savon', 'on', ['ou', 'oi', 'eu'], 'Il fait de la mousse.'], ['roi', 'oi', ['ou', 'on', 'eu'], 'Il porte une couronne.', 'roi'], ['étoile', 'oi', ['ou', 'on', 'ai'], 'Elle brille dans la nuit.', 'etoile'],
    ['poisson', 'oi', ['ou', 'on', 'eu'], 'Il nage dans l’eau.'], ['voiture', 'oi', ['ou', 'on', 'eu'], 'Elle roule sur la route.'], ['noir', 'oi', ['ou', 'on', 'eu'], 'La couleur de la nuit.']
  ];
  var AN_IN = [
    ['lapin', 'in', ['an', 'ou', 'oi'], 'Il a de longues oreilles.', 'lapin'], ['pantalon', 'an', ['in', 'on', 'ou'], 'Il habille les jambes.', 'pantalon'], ['sapin', 'in', ['ou', 'on', 'oi'], 'L’arbre de Noël.'],
    ['maman', 'an', ['in', 'on', 'ou'], 'Elle a un enfant.', '', 3], ['jardin', 'in', ['an', 'ou', 'oi'], 'On y fait pousser des fleurs.'], ['orange', 'an', ['in', 'ou', 'oi'], 'Un fruit rond et sucré.', 'orange'],
    ['matin', 'in', ['an', 'oi'], 'Le début de la journée.'], ['manteau', 'an', ['in', 'on', 'ou'], 'On le met quand il fait froid.'], ['moulin', 'in', ['an', 'on', 'ou'], 'Ses ailes tournent avec le vent.'],
    ['chanter', 'an', ['in', 'on', 'oi'], 'Faire de la musique avec sa voix.'], ['dent', 'en', ['in', 'ou'], 'On la brosse matin et soir.'], ['requin', 'in', ['an', 'on', 'ou'], 'Un grand poisson aux dents pointues.'],
    ['éléphant', 'an', ['in', 'on', 'ou'], 'Il a une trompe.', 'elephant'], ['singe', 'in', ['an', 'ou', 'oi'], 'Il grimpe aux arbres.']
  ];
  var CH_GN_ILL = [
    ['vache', 'ch', ['gn', 'ph', 'v'], 'Elle donne du lait.', 'vache'], ['champignon', 'gn', ['ch', 'ph', 'qu'], 'Il pousse dans la forêt.'], ['montagne', 'gn', ['ch', 'ill', 'ph'], 'Plus haute qu’une colline.'],
    ['papillon', 'ill', ['gn', 'ch', 'v'], 'Il vole de fleur en fleur.', 'papillon'], ['grenouille', 'ill', ['ch', 'gn', 'ph'], 'Elle saute dans la mare.'], ['abeille', 'ill', ['ch', 'gn', 'ph'], 'Elle fabrique le miel.'],
    ['bouteille', 'ill', ['ch', 'gn', 'ph'], 'On y met de l’eau.'], ['cheval', 'ch', ['gn', 'ph', 'qu'], 'Il galope.'], ['chocolat', 'ch', ['gn', 'ph', 'qu'], 'Un délice brun et sucré.'],
    ['peigne', 'gn', ['ch', 'qu', 'ph'], 'Il démêle les cheveux.'], ['araignée', 'gn', ['ch', 'ph', 'qu'], 'Elle tisse une toile.'], ['agneau', 'gn', ['ch', 'ill', 'ph'], 'Le petit du mouton.'],
    ['photo', 'ph', ['ch', 'gn', 'qu'], 'Une image prise avec un appareil.'], ['dauphin', 'ph', ['ch', 'gn', 'qu'], 'Il bondit hors de la mer.'], ['machine', 'ch', ['gn', 'ph', 'qu'], 'Elle travaille dans l’usine.']
  ];
  var EAU_AI = [
    ['bateau', 'eau', ['ai', 'ou', 'oi'], 'Il flotte sur l’eau.', 'bateau'], ['chapeau', 'eau', ['ai', 'oi', 'ou'], 'On le pose sur la tête.', 'chapeau'], ['gâteau', 'eau', ['ou', 'oi'], 'On souffle ses bougies.', 'gateau'],
    ['maison', 'ai', ['eau', 'ou', 'eu'], 'On y habite.', 'maison'], ['lait', 'ai', ['ou', 'oi', 'eau'], 'Une boisson blanche.'], ['balai', 'ai', ['ou', 'oi', 'eau'], 'Il nettoie le sol.'],
    ['neige', 'ei', ['ou', 'oi', 'au'], 'Elle tombe en flocons blancs.'], ['reine', 'ei', ['ou', 'au', 'oi'], 'Elle porte une couronne.'], ['jaune', 'au', ['ou', 'oi', 'ai'], 'La couleur du soleil.'],
    ['chaud', 'au', ['ou', 'oi', 'ai'], 'Le contraire de froid.'], ['oiseau', 'eau', ['ou', 'ai', 'oi'], 'Il vole et il chante.'], ['fraise', 'ai', ['ou', 'oi', 'au'], 'Un petit fruit rouge.'],
    ['château', 'eau', ['ou', 'oi'], 'La maison du roi.'], ['épaule', 'au', ['ou', 'oi', 'ai'], 'Elle relie le bras au corps.']
  ];
  var M_B_P = [
    ['tambour', 'am', ['an', 'om', 'on'], 'On le frappe avec des baguettes.'], ['champignon', 'am', ['an', 'om', 'on'], 'Il pousse dans la forêt.'], ['jambe', 'am', ['an', 'om', 'on'], 'Elle sert à marcher.'],
    ['lampe', 'am', ['an', 'om', 'on'], 'Elle éclaire.'], ['chambre', 'am', ['an', 'om', 'on'], 'La pièce où l’on dort.'], ['pompier', 'om', ['on', 'am', 'an'], 'Il éteint le feu.'],
    ['trompette', 'om', ['on', 'am', 'an'], 'Un instrument où l’on souffle.'], ['nombre', 'om', ['on', 'am', 'an'], 'Dix en est un.'], ['compote', 'om', ['on', 'am', 'an'], 'Des fruits cuits et écrasés.'],
    ['pantalon', 'an', ['am', 'om', 'on'], 'Il habille les jambes.', 'pantalon'], ['montagne', 'on', ['om', 'am', 'an'], 'Plus haute qu’une colline.'], ['chanson', 'an', ['am', 'om', 'on'], 'On la chante.'],
    ['ronde', 'on', ['om', 'am', 'an'], 'On la danse en se tenant la main.'], ['timbre', 'im', ['in', 'am', 'an'], 'On le colle sur l’enveloppe.'], ['simple', 'im', ['in', 'om', 'on'], 'Le contraire de compliqué.'],
    ['emmener', 'em', ['en', 'om', 'on'], 'Prendre quelqu’un avec soi.'], ['novembre', 'em', ['en', 'om', 'on'], 'Le mois avant décembre.'], ['dent', 'en', ['em', 'om', 'im'], 'On la brosse matin et soir.'],
    ['printemps', 'in', ['im', 'am', 'an'], 'La saison des fleurs.'], ['singe', 'in', ['im', 'am', 'an'], 'Il grimpe aux arbres.']
  ];

  // lettres muettes : [mot, rang de la lettre muette, un mot de la famille où on l'entend]
  var MUETTES = [
    ['chat', 3, 'chaton'], ['loup', 3, ''], ['lit', 2, 'literie'], ['souris', 5, ''], ['nid', 2, ''], ['grand', 4, 'grande'], ['riz', 2, 'rizière'], ['renard', 5, 'renarde'],
    ['tapis', 4, 'tapisser'], ['canard', 5, ''], ['radis', 4, ''], ['bras', 3, 'brassard'], ['drap', 3, 'draperie'], ['sirop', 4, ''], ['lézard', 5, ''], ['petit', 4, 'petite'],
    ['gros', 3, 'grosse'], ['dos', 2, 'dossier'], ['chocolat', 7, 'chocolatier'], ['lourd', 4, 'lourde'], ['froid', 4, 'froide'], ['nuit', 3, ''], ['bois', 3, 'boisé'], ['camp', 3, 'camper'],
    ['long', 3, 'longue'], ['blanc', 4, ''], ['banc', 3, ''], ['pied', 3, ''], ['outil', 4, ''], ['gentil', 5, ''],
    ['hibou', 0, ''], ['hôtel', 0, ''], ['huit', 0, ''], ['thé', 1, ''], ['sept', 2, ''], ['hiver', 0, ''], ['hamac', 0, ''], ['héron', 0, ''], ['hamster', 0, ''], ['thon', 1, '']
  ];
  function muettes() {
    return MUETTES.map(function (d) {
      var m = d[0], i = d[1], l = m.charAt(i);
      return { id: 'muette-' + m, k: 'muette', groupe: i === m.length - 1 ? 'fin' : 'ailleurs', court: 'Touche la lettre qui ne s’entend pas.', dit: 'Quelle lettre ne s’entend pas dans le mot : ' + m + ' ?', mot: m, rang: i,
        aide: function (j, essai) {
          var x = m.charAt(j);
          if (essai > 1) return (i === m.length - 1 ? 'Regarde la fin du mot.' : l === 'h' ? 'Cherche un h : il ne fait jamais de bruit tout seul.' : 'Regarde au milieu du mot.') + ' Dis « ' + m + ' » à voix haute : quelle lettre n’a servi à rien ?';
          return 'Dis le mot à voix haute : ' + m + '. La lettre « ' + x + ' » sert à quelque chose ici. Cherche celle qui ne fait aucun bruit.';
        },
        fin: { mot: [m.slice(0, i), l, m.slice(i + 1)], muet: true, dit: 'Dans ' + m + ', le ' + (l === 'h' ? 'h' : l) + ' est muet.' + (d[2] ? ' On l’entend dans : ' + d[2] + '.' : '') ,
          note: d[2] ? 'On l’entend dans « ' + d[2] + ' ».' : (l === 'h' ? 'Le h ne s’entend jamais tout seul.' : 'On écrit le ' + l + ', mais on ne le dit pas.') } };
    });
  }

  // fabriquer un mot : [mot en syllabes, syllabe en trop, indice, image]
  var MOTS3 = [
    ['pan-ta-lon', 'ton', 'Il habille les jambes.', 'pantalon'], ['ro-bi-net', 'ba', 'On le tourne pour faire couler l’eau.'], ['do-mi-no', 'ma', 'Un jeu avec des points.', 'domino'],
    ['cho-co-lat', 'ta', 'Un délice brun et sucré.'], ['é-lé-phant', 'pan', 'Il a une trompe.', 'elephant'], ['ca-na-pé', 'po', 'On s’y assoit dans le salon.'],
    ['to-ma-te', 'ta', 'Un fruit rouge du potager.', 'tomate'], ['a-ni-mal', 'mo', 'Le chat en est un.'], ['la-va-bo', 'bi', 'On s’y lave les mains.'],
    ['ci-né-ma', 'mi', 'On y regarde des films.'], ['pa-ra-sol', 'sal', 'Il fait de l’ombre sur la plage.'], ['sa-me-di', 'da', 'Le jour avant dimanche.'],
    ['ca-rot-te', 'ra', 'Un légume orange qui pousse sous la terre.'], ['kan-gou-rou', 'ron', 'Il saute, avec une poche sur le ventre.'], ['con-fi-tu-re', 'ti', 'On l’étale sur le pain.'],
    ['té-lé-pho-ne', 'pa', 'Il sonne, et on dit « allô ».'], ['a-na-nas', 'ni', 'Un fruit avec des feuilles sur la tête.', 'ananas'], ['cham-pi-gnon', 'gna', 'Il pousse dans la forêt.']
  ];
  function mots3(h) {
    return MOTS3.map(function (d) {
      var s = d[0].split('-'), m = s.join('');
      return { id: 'mot3-' + m, k: 'assemble', court: 'Fabrique le mot. Une syllabe est en trop.', dit: 'Fabrique le mot : ' + m + '. Attention, une syllabe est en trop.', ecrit: 'Fabrique le mot de l’indice. Attention, une syllabe est en trop.',
        montre: { indice: d[2], image: d[3] || '' }, tuiles: melange(s.concat([d[1]]), h), solution: s, genre: 'syll', mot: m,
        aide: function (essai, rang) {
          return essai > 1 ? 'La syllabe numéro ' + (rang + 1) + ' est « ' + acc(s[rang]) + ' ». Redis le mot lentement, syllabe après syllabe.'
            : 'Dis le mot lentement en tapant dans tes mains. Quelle syllabe entends-tu en premier ? Et ensuite ?';
        },
        fin: { image: d[3] || '', syllabes: s, dit: s.map(acc).join(', ') + ' : ' + m + ' !' } };
    });
  }

  // un seul vrai mot parmi quatre ; puis un seul intrus qui ne veut rien dire
  var VRAIS = [['tulipe', 'tulope', 'tilupe', 'talipe'], ['cartable', 'cartoble', 'cratable', 'cartabe'], ['fromage', 'fromuge', 'frimage', 'fromige'], ['crocodile', 'crocodule', 'cricodole', 'crocadile'],
    ['parapluie', 'parapluse', 'paraploie', 'parupluie'], ['bouteille', 'bouteulle', 'bauteille', 'boutaille'], ['escargot', 'escurgot', 'escargit', 'ascargot'], ['banane', 'banone', 'banine', 'bonane'],
    ['fourmi', 'fourma', 'farmi', 'fourmo'], ['citron', 'citran', 'cotron', 'citrun'], ['girafe', 'girofe', 'garife', 'girafu'], ['poussin', 'poussan', 'paussin', 'poussun']];
  var INTRUS = [['toble', 'table', 'chaise', 'lampe'], ['chavon', 'chien', 'cheval', 'chèvre'], ['jaume', 'rouge', 'vert', 'bleu'], ['sarmedi', 'lundi', 'mardi', 'jeudi'], ['pirche', 'pomme', 'poire', 'pêche'],
    ['nuoge', 'lune', 'soleil', 'étoile'], ['jombe', 'main', 'pied', 'tête'], ['fenâtre', 'porte', 'mur', 'toit'], ['crayin', 'livre', 'cahier', 'stylo'], ['beurri', 'pain', 'lait', 'fromage']];
  function vraisMots(h) {
    return VRAIS.map(function (d) {
      return { id: 'vrai-' + d[0], k: 'choix', court: 'Un seul est un vrai mot. Lequel ?', dit: 'Lis les quatre étiquettes. Une seule porte un vrai mot. Laquelle ?',
        montre: { pancarte: 'Un seul vrai mot' }, options: options(d[0], d.slice(1), 'mot', h), vrais: [d[0]], faux: d.slice(1),
        aide: function (v) { return '« ' + v + ' » ne veut rien dire : essaie de le lire lettre après lettre. Cherche un mot que tu connais.'; },
        fin: { texte: d[0], dit: d[0] + ' : c’est un vrai mot !' } };
    }).concat(INTRUS.map(function (d) {
      return { id: 'intrus-' + d[0], k: 'choix', court: 'Trouve l’intrus : ce n’est pas un mot.', dit: 'Lis les quatre étiquettes. Trois sont de vrais mots. Trouve l’intrus, qui ne veut rien dire.',
        montre: { pancarte: 'Chasse le faux mot' }, options: options(d[0], d.slice(1), 'mot', h), vrais: d.slice(1), faux: [d[0]],
        aide: function (v) { return '« ' + v + ' » est un vrai mot, tu le connais. Cherche l’étiquette qui ne veut rien dire.'; },
        fin: { texte: d[0], barre: true, dit: 'Bien vu ! ' + d[0] + ' n’existe pas.' } };
    }));
  }

  // s entre deux voyelles : trois mots à ranger selon le bruit du s
  var S_Z = ['rose', 'valise', 'maison', 'cousin', 'oiseau', 'désert', 'poison', 'musique', 'chemise', 'fraise', 'cerise', 'vase', 'trésor', 'visage'];
  var S_SS = ['tasse', 'poisson', 'coussin', 'dessert', 'chaussette', 'boisson', 'brosse', 'classe', 'poussin', 'casser'];
  var S_S = ['danse', 'ourson', 'veste', 'soleil', 'salade', 'castor', 'course', 'sirop'];
  var VOY = 'aàâeéèêëiîïoôuùûy';
  function bruitDuS(m) {   // la règle, appliquée lettre à lettre : le verifier la compare aux listes
    var i = m.indexOf('s'); if (i < 0) return '';
    if (m.charAt(i + 1) === 's') return 's';
    return i > 0 && VOY.indexOf(m.charAt(i - 1)) >= 0 && VOY.indexOf(m.charAt(i + 1)) >= 0 && m.charAt(i + 1) !== '' ? 'z' : 's';
  }
  function pourquoiS(m) {
    var i = m.indexOf('s');
    if (m.charAt(i + 1) === 's') return 'Dans « ' + m + ' », il y a deux s : ça siffle, [s].';
    if (bruitDuS(m) === 'z') return 'Dans « ' + m + ' », le s est tout seul entre « ' + m.charAt(i - 1) + ' » et « ' + m.charAt(i + 1) + ' », deux voyelles : il fait [z].';
    return i === 0 ? 'Dans « ' + m + ' », le s est au début du mot : il siffle, [s].' : 'Dans « ' + m + ' », le s touche une consonne, « ' + (VOY.indexOf(m.charAt(i - 1)) < 0 ? m.charAt(i - 1) : m.charAt(i + 1)) + ' » : il siffle, [s].';
  }
  function tris(h) {
    var out = [], z = melange(S_Z, h), ss = melange(S_SS, h), s = melange(S_S, h), i;
    for (i = 0; i < 10; i++) {
      var trio = i % 2 ? [z[i], ss[i % ss.length], z[(i + 5) % z.length]] : [z[i], ss[i % ss.length], s[i % s.length]];
      trio = melange(trio, h);
      out.push({ id: 'tri-' + trio.slice().sort().join('-'), k: 'tri', court: 'Le s fait-il « sss » ou « zzz » ?', dit: 'Lis chaque mot. Le s fait-il [s], ou [z] ?',
        cartes: trio.map(function (m) { return { mot: m, bac: bruitDuS(m) }; }),
        aide: function (fautes) { return pourquoiS(fautes[0]) + ' Un seul s entre deux voyelles fait [z]. Pour qu’il siffle, on en met deux.'; },
        fin: { dit: trio.join(', ') + '. Un s entre deux voyelles fait [z].' } });
    }
    return out;
  }

  // lire une phrase et choisir l'image : [phrase, bonne scène, [scène fausse, mot à relire]…]
  var T = ['table', 100, 86, 1], P = ['pont', 100, 75, 1.5];
  var SCENES = [
    ['Le chat est sous la table.', [T, ['chat', 100, 104, .48]], [[T, ['chat', 100, 42, .5]], 'sous'], [[T, ['souris', 100, 110, .45]], 'chat'], [[['table', 74, 86, .9], ['chat', 162, 104, .45]], 'sous']],
    ['Le ballon est sur la table.', [T, ['ballon', 100, 49, .42]], [[T, ['ballon', 100, 108, .42]], 'sur'], [[T, ['gateau', 100, 44, .5]], 'ballon'], [[T, ['gateau', 100, 108, .42]], 'ballon']],
    ['Le bateau passe sous le pont.', [P, ['bateau', 100, 110, .42]], [[P, ['train', 100, 30, .5]], 'bateau'], [[P, ['canard', 100, 108, .42]], 'bateau'], [[P, ['bateau', 100, 30, .42]], 'sous']],
    ['Je vois trois pommes.', [['pomme', 46, 74, .5], ['pomme', 100, 74, .5], ['pomme', 154, 74, .5]], [[['pomme', 70, 74, .5], ['pomme', 130, 74, .5]], 'trois'], [[['fleur', 46, 74, .5], ['fleur', 100, 74, .5], ['fleur', 154, 74, .5]], 'pommes'], [[['pomme', 100, 74, .6]], 'trois']],
    ['La souris est sur le chapeau.', [['chapeau', 100, 90, .8], ['souris', 100, 53, .45]], [[['chapeau', 70, 90, .8], ['souris', 154, 108, .45]], 'sur'], [[['chapeau', 100, 90, .8], ['chat', 100, 46, .45]], 'souris'], [[['chapeau', 100, 62, .8], ['souris', 100, 112, .4]], 'sur']],
    ['Le lapin est à côté de la maison.', [['maison', 72, 78, .9], ['lapin', 150, 96, .5]], [[['maison', 100, 86, .8], ['lapin', 100, 38, .4]], 'à côté'], [[['maison', 72, 78, .9], ['mouton', 150, 96, .5]], 'lapin'], [[['arbre', 72, 78, .9], ['lapin', 150, 96, .5]], 'maison']],
    ['La lune brille au-dessus de la maison.', [['maison', 100, 92, .7], ['lune', 100, 34, .4]], [[['maison', 100, 92, .7], ['soleil', 100, 34, .42]], 'lune'], [[['arbre', 100, 88, .75], ['lune', 100, 34, .4]], 'maison'], [[['maison', 100, 92, .7], ['etoile', 100, 34, .36]], 'lune']],
    ['Le robot tient une fleur.', [['robot', 86, 76, .9], ['fleur', 123, 71, .5]], [[['robot', 86, 76, .9], ['ballon', 126, 104, .3]], 'fleur'], [[['robot', 86, 76, .9], ['etoile', 124, 84, .34]], 'fleur'], [[['robot', 86, 76, .9], ['pomme', 124, 76, .34]], 'fleur']],
    ['Deux étoiles brillent au-dessus du bateau.', [['bateau', 100, 92, .7], ['etoile', 66, 32, .32], ['etoile', 134, 32, .32]], [[['bateau', 100, 92, .7], ['etoile', 100, 32, .32]], 'Deux'], [[['maison', 100, 92, .7], ['etoile', 66, 32, .32], ['etoile', 134, 32, .32]], 'bateau'], [[['bateau', 100, 92, .7], ['nuage', 64, 32, .34], ['nuage', 136, 32, .34]], 'étoiles']],
    ['L’avion vole au-dessus du nuage.', [['nuage', 100, 84, .9], ['avion', 100, 34, .55]], [[['nuage', 100, 30, .9], ['avion', 100, 96, .55]], 'au-dessus'], [[['nuage', 100, 84, .9], ['fusee', 100, 36, .5]], 'avion'], [[['maison', 100, 92, .7], ['avion', 100, 30, .5]], 'nuage']],
    ['Le canard est sur le robot.', [['robot', 100, 88, .75], ['canard', 100, 36, .4]], [[['robot', 80, 84, .8], ['canard', 156, 106, .4]], 'sur'], [[['robot', 100, 88, .75], ['chat', 100, 36, .4]], 'canard'], [[['table', 100, 92, .85], ['canard', 100, 48, .4]], 'robot']],
    ['Il y a deux tortues et un lapin.', [['tortue', 44, 100, .45], ['tortue', 96, 100, .45], ['lapin', 154, 94, .5]], [[['tortue', 44, 100, .45], ['lapin', 100, 94, .5], ['lapin', 154, 94, .5]], 'deux tortues'], [[['tortue', 44, 100, .45], ['tortue', 96, 100, .45], ['chat', 154, 94, .5]], 'lapin'], [[['tortue', 66, 100, .45], ['lapin', 140, 94, .5]], 'deux tortues']],
    ['Le train roule sous la lune.', [['train', 100, 94, .6], ['lune', 150, 36, .4]], [[['train', 100, 94, .6], ['soleil', 150, 36, .42]], 'lune'], [[['velo', 100, 96, .55], ['lune', 150, 36, .4]], 'train'], [[['train', 100, 94, .6], ['etoile', 150, 36, .36]], 'lune']]
  ];
  function scenes(h) {
    return SCENES.map(function (d, i) {
      var o = melange([{ k: 'scene', v: d[1], ok: true }, { k: 'scene', v: d[2][0], ok: false, cle: d[2][1] }, { k: 'scene', v: d[3][0], ok: false, cle: d[3][1] }, { k: 'scene', v: d[4][0], ok: false, cle: d[4][1] }], h);
      return { id: 'scene-' + i, k: 'choix', court: 'Lis la phrase, puis choisis la bonne image.', dit: 'Lis la phrase dans ta tête, puis choisis la bonne image.',
        montre: { phrase: d[0] }, options: o, large: true,
        aide: function (v, opt) { return 'Pas tout à fait. Relis bien ' + (/ /.test(opt.cle) ? 'les mots' : 'le mot') + ' « ' + opt.cle + ' », puis regarde chaque image.'; },
        fin: { phrase: d[0], scene: d[1], dit: d[0] } };
    });
  }

  // remettre une phrase en ordre : la majuscule ouvre, le point ferme, et un seul ordre est possible
  var PHRASES = ['Le chat boit du lait.', 'La lune brille dans le ciel.', 'Mon chien court très vite.', 'Le lapin mange une carotte.', 'Papa lit un gros livre.', 'La poule a pondu un œuf.',
    'Le bateau flotte sur l’eau.', 'Il pleut sur le jardin.', 'Ma sœur dessine un mouton.', 'Le petit robot soude des lettres.', 'Les oiseaux chantent le matin.', 'Nous allons à la plage.',
    'Tu as un joli chapeau rouge.', 'Le loup hurle dans la forêt.'];
  function ordres(h) {
    return PHRASES.map(function (p, i) {
      var mots = p.split(' '), t = melange(mots, h), essais = 0;
      while (t.join(' ') === p && essais++ < 20) t = melange(mots, h);
      return { id: 'ordre-' + i, k: 'assemble', court: 'Remets la phrase dans l’ordre.', dit: 'Remets les étiquettes dans l’ordre pour fabriquer une phrase.',
        montre: { pancarte: 'Une phrase à remonter' }, tuiles: t, solution: mots, genre: 'mot', phrase: p,
        aide: function (essai, rang) {
          if (essai < 2) return 'Une phrase commence par une majuscule et finit par un point. Cherche d’abord ces deux étiquettes.';
          return rang === 0 ? 'Le premier mot est celui qui porte la majuscule : « ' + mots[0] + ' ».' : 'Après « ' + mots[rang - 1] + ' », il faut « ' + mots[rang] + ' ». Relis depuis le début.';
        },
        fin: { phrase: p, dit: p } };
    });
  }

  /* ═════════════════════════ les étapes ═════════════════════════ */
  // Chaque machine des 4 ans ne propose que des lettres déjà présentées (verifier.js le contrôle) :
  // 1 : a, i, o seulement (trois caisses) ; 2 : surtout u et é, les nouvelles, parmi les cinq voyelles ; 4 : m, l, s, r entre elles ; 5 : les dix consonnes.
  var AIO = ['a', 'i', 'o'], MLSR = ['m', 'l', 's', 'r'];
  var L4 = { a: lettres(AIO, AIO), c: lettres(MLSR, MLSR), d: lettres(['p', 't', 'f', 'v', 'b', 'n'], CONSONNES),
    b: function (h) { return lettres(['u', 'é'], VOYELLES)(h).concat(pioche(lettres(AIO, VOYELLES)(h), 4, h)); } };
  var CONNUES = { 0: AIO, 1: VOYELLES, 3: MLSR.concat(VOYELLES), 4: ALPHABET };   // les lettres permises, machine par machine
  var G7 = { a: trous('ou', OU_ON_OI), b: trous('an', AN_IN), c: trous('ch', CH_GN_ILL), d: trous('eau', EAU_AI), m: trous('mbp', M_B_P, true) };
  var ETAPES = {
    4: [
      { titre: 'Les voyelles a, i, o', signe: 'a i o', but: 6, lecon: 'Les lettres chantent ! Écoute le son, puis touche la bonne lettre sur le tapis. Chaque lettre existe en petit et en grand.', retiens: 'a, i, o sont des voyelles : des lettres qui chantent toutes seules.', reserve: L4.a },
      { titre: 'Les voyelles u et é', signe: 'u é', but: 6, lecon: 'Voici u et é. Écoute bien, et touche la lettre qui chante.', retiens: 'Tu connais cinq voyelles : a, i, o, u et é.', reserve: L4.b },
      { titre: 'Le début des mots', signe: 'a…', but: 6, lecon: 'Chaque mot commence par un son. Trouve le dessin qui commence par le son que tu entends.', retiens: 'Pour trouver le premier son d’un mot, on le dit lentement : aaa… ananas.', reserve: debuts },
      { titre: 'Les lettres m, l, s, r', signe: 'm l s r', but: 6, lecon: 'Ces lettres font du bruit : [m], [l], [s], [r]. Écoute, puis touche la bonne.', retiens: 'm fait [m], l fait [l], s fait [s], r fait [r].', reserve: L4.c },
      { titre: 'Six nouvelles lettres', signe: 'p t f v', but: 6, lecon: 'Encore des lettres : [p], [t], [f], [v], [b], [n]. Écoute, puis touche la bonne.', retiens: 'p, t, f, v, b, n : six lettres de plus. Tu en connais déjà quinze !', reserve: L4.d },
      { titre: 'La première lettre', signe: 'm…', but: 6, lecon: 'Regarde le dessin, écoute le mot. Par quelle lettre commence-t-il ?', retiens: 'La première lettre d’un mot s’écrit tout à gauche : m pour moto.', reserve: initiales },
      { titre: 'Compter les syllabes', signe: '1 2 3', but: 6, lecon: 'Les mots se coupent en morceaux : les syllabes. Tape sur le tambour une fois pour chaque morceau.', retiens: 'Une syllabe, c’est un coup de voix. Mo, to : deux syllabes dans moto.', reserve: compter },
      { titre: 'Défi : la soudure', signe: 'm+a', but: 6, lecon: 'Deux lettres soudées font une syllabe : [m] et [a], ça fait ma. Pose la première lettre, puis la deuxième.', retiens: 'Une consonne et une voyelle soudées font une syllabe : m et a, ma.', reserve: souder },
      { titre: 'Défi : lire une syllabe', signe: 'li', but: 6, lecon: 'Écoute la syllabe, puis trouve la caisse où elle est écrite.', retiens: 'On lit de gauche à droite : d’abord la consonne, ensuite la voyelle.', reserve: lireSyllabe },
      { titre: 'Défi : le début du mot', signe: 'mo…', but: 6, lecon: 'Regarde le dessin. Par quelle syllabe commence le mot ?', retiens: 'Un mot commence par une syllabe : mo, comme dans moto.', reserve: attaques },
      { titre: 'Défi : fabriquer un mot', signe: 'mo+to', but: 5, lecon: 'Deux syllabes soudées font un mot. Attention : une caisse est en trop !', retiens: 'Deux syllabes dans le bon ordre font un mot : mo, to… moto !', reserve: mots2 },
      { titre: 'Le grand atelier', signe: '★', but: 7, lecon: 'Tu connais toutes les machines. On mélange tout !', retiens: 'Des lettres aux syllabes, des syllabes aux mots : voilà comment on lit !', reserve: melee([debuts, initiales, compter, souder, lireSyllabe, attaques, mots2], 3) }
    ],
    7: [
      { titre: 'Les sons ou, on, oi', signe: 'ou on oi', but: 6, lecon: 'Deux lettres peuvent faire un seul son : o et u font « ou », o et n font « on », o et i font « oi ». Complète chaque mot.', retiens: '« ou » comme dans loup, « on » comme dans pont, « oi » comme dans roi.', reserve: G7.a },
      { titre: 'Les sons an et in', signe: 'an in', but: 6, lecon: '« an » comme dans maman, « in » comme dans lapin. Le son « an » s’écrit aussi « en », comme dans dent.', retiens: '« an » ou « en » comme dans maman et dent, « in » comme dans lapin.', reserve: G7.b },
      { titre: 'ch, gn, ill, ph', signe: 'ch gn ill', but: 6, lecon: 'c et h font [ch], g et n font [gn] comme dans montagne, i, l, l font [ill] comme dans papillon, p et h font [f].', retiens: '« ch » comme dans chat, « gn » comme dans montagne, « ill » comme dans papillon, « ph » comme dans photo.', reserve: G7.c },
      { titre: 'eau, au, ai, ei', signe: 'eau ai', but: 6, lecon: '« eau » et « au » font le son o. « ai » et « ei » font le son è, comme dans maison et neige.', retiens: '« eau » et « au » se lisent o. « ai » et « ei » se lisent è.', reserve: G7.d },
      { titre: 'Les lettres muettes', signe: 'cha(t)', but: 6, lecon: 'Certaines lettres s’écrivent mais ne s’entendent pas : le t de chat, le h de hibou. Touche la lettre muette.', retiens: 'Pour trouver une lettre muette, pense à un mot de la même famille : chat, chaton.', reserve: muettes },
      { titre: 'Fabriquer un mot', signe: 'pan·ta·lon', but: 5, lecon: 'Soude les syllabes dans l’ordre pour fabriquer le mot. Attention : une syllabe est en trop.', retiens: 'Pour écrire un long mot, on le dit syllabe après syllabe.', reserve: mots3 },
      { titre: 'Mot ou pas mot ?', signe: 'mot ?', but: 6, lecon: 'La machine fabrique parfois des mots qui n’existent pas. Lis bien chaque étiquette, jusqu’au bout.', retiens: 'Pour bien lire un mot, on regarde toutes ses lettres, jusqu’à la dernière.', reserve: vraisMots },
      { titre: 'm devant m, b, p', signe: 'm b p', but: 6, lecon: 'Devant m, b ou p, on écrit m à la place de n : une lampe, un tambour, emmener. Regarde toujours la lettre d’après.', retiens: 'Devant m, b ou p, on écrit m au lieu de n : lampe, tambour. Il y a quelques exceptions, comme bonbon !', reserve: G7.m },
      { titre: 's entre deux voyelles', signe: 's = z', but: 4, lecon: 'Un seul s entre deux voyelles fait presque toujours « zzz » : une rose. Pour qu’il siffle « sss », on en met deux : une tasse.', retiens: 'Un seul s entre deux voyelles fait presque toujours [z] : rose. Deux s font [s] : tasse.', reserve: tris },
      { titre: 'Lire une phrase', signe: 'Abc.', but: 6, lecon: 'Lis la phrase en entier, puis choisis l’image qui dit la même chose. Chaque petit mot compte !', retiens: 'Dans une phrase, les petits mots comptent : sur, sous, à côté, deux, trois…', reserve: scenes },
      { titre: 'La phrase en ordre', signe: '1 2 3.', but: 4, lecon: 'Les étiquettes sont mélangées. Une phrase commence par une majuscule et finit par un point.', retiens: 'Une phrase commence par une majuscule et finit par un point.', reserve: ordres },
      { titre: 'Le grand atelier', signe: '★', but: 7, lecon: 'Tu connais toutes les machines de la fabrique. On mélange tout !', retiens: 'Sons, lettres muettes, mots, phrases : tu sais lire de tout !', reserve: melee([G7.a, G7.b, G7.c, G7.d, muettes, mots3, vraisMots, G7.m, tris, scenes, ordres], 2) }
    ]
  };

  // L'ordre des machines, du plus simple au plus difficile. La progression est gardée par rang : `memo` est la case d'origine de chaque machine,
  // elle ne change jamais, et une machine réparée le reste quand l'ordre change.
  // 4 ans : on tape les syllabes dès le début (moyenne section) ; souder et lire des syllabes, c'est déjà le CP : des défis, à la fin.
  // 7 ans : les sons, les mots, puis tout de suite les phrases ; les règles d'écriture (lettres muettes, s ou ss, m devant m, b, p) viennent ensuite.
  var ORDRE = { 4: [0, 6, 1, 2, 3, 4, 5, 7, 8, 9, 10, 11], 7: [0, 1, 2, 3, 6, 5, 9, 10, 4, 8, 7, 11] };
  [4, 7].forEach(function (a) { var l = ETAPES[a]; l.forEach(function (e, i) { e.memo = i; }); ETAPES[a] = ORDRE[a].map(function (i) { return l[i]; }); });

  var api = { IMAGES: IMAGES, SONS: SONS, ETAPES: ETAPES, SYLLABES: SYLLABES, MOTS2: MOTS2, MOTS3: MOTS3, ATTAQUES: ATTAQUES, PHRASES: PHRASES, S: { z: S_Z, ss: S_SS, s: S_S },
    COMME: COMME, CONNUES: CONNUES, MUETTES: MUETTES, mot: mot, leMot: leMot, syll: syll, sonDe: sonDe, parle: parle, affiche: affiche, prononce: prononce, bruitDuS: bruitDuS, pourquoiS: pourquoiS, melange: melange, trous: trous, SCENES: SCENES };
  racine.Lecture = api;
  if (typeof module !== 'undefined' && module.exports) module.exports = api;
})(typeof window !== 'undefined' ? window : globalThis);
