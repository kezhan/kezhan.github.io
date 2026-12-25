// Le cirque des mots : le lexique, les phrases et les exercices des deux premiers paliers (petits.js et grands.js ajoutent les autres).
// Lu par le jeu et par verifier.js (node verifier.js), qui retire tous les exercices et recalcule chaque réponse de son côté.
(function (racine) {
  'use strict';

  /* ───────────── petits outils ───────────── */
  function melange(t, rng) { var a = t.slice(), i, j, x; for (i = a.length - 1; i > 0; i--) { j = Math.floor(rng() * (i + 1)); x = a[i]; a[i] = a[j]; a[j] = x; } return a; }
  function pioche(t, rng) { return t[Math.floor(rng() * t.length)]; }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function g(s) { return '« ' + s + ' »'; }
  // n exercices en variant les catégories (item.c) : on vide tour à tour des paquets mélangés
  function equilibre(base, n, rng) {
    var paquets = {}, cles = [], out = [], i = 0, vides = 0;
    base.forEach(function (it) { var c = it.c || ''; if (!paquets[c]) { paquets[c] = []; cles.push(c); } paquets[c].push(it); });
    cles = melange(cles, rng); cles.forEach(function (c) { paquets[c] = melange(paquets[c], rng); });
    while (out.length < n && vides < cles.length) {
      var p = paquets[cles[i % cles.length]]; i++;
      if (p.length) { out.push(p.pop()); vides = 0; } else vides++;
    }
    return melange(out, rng);
  }

  /* ───────────── 4 ans : les mots illustrés ───────────── */
  // g : genre ; f : famille ; r : la rime (voyelle.consonnes finales, comme on l'entend)
  var NOMS = {
    'chat': { g: 'm', f: 'animaux', r: 'a.' }, 'lapin': { g: 'm', f: 'animaux', r: 'in.' }, 'poisson': { g: 'm', f: 'animaux', r: 'on.' }, 'lion': { g: 'm', f: 'animaux', r: 'on.' },
    'souris': { g: 'f', f: 'animaux', r: 'i.' }, 'poule': { g: 'f', f: 'animaux', r: 'ou.l' }, 'girafe': { g: 'f', f: 'animaux', r: 'a.f' }, 'tortue': { g: 'f', f: 'animaux', r: 'u.' },
    'hibou': { g: 'm', f: 'animaux', r: 'ou.' }, 'mouton': { g: 'm', f: 'animaux', r: 'on.' },
    'pomme': { g: 'f', f: 'fruits', r: 'o.m' }, 'banane': { g: 'f', f: 'fruits', r: 'a.n' }, 'fraise': { g: 'f', f: 'fruits', r: 'è.z' }, 'poire': { g: 'f', f: 'fruits', r: 'a.r' },
    'citron': { g: 'm', f: 'fruits', r: 'on.' }, 'cerise': { g: 'f', f: 'fruits', r: 'i.z' }, 'raisin': { g: 'm', f: 'fruits', r: 'in.' }, 'prune': { g: 'f', f: 'fruits', r: 'u.n' },
    'chapeau': { g: 'm', f: 'habits', r: 'o.' }, 'chaussette': { g: 'f', f: 'habits', r: 'è.t' }, 'pantalon': { g: 'm', f: 'habits', r: 'on.' }, 'robe': { g: 'f', f: 'habits', r: 'o.b' },
    'manteau': { g: 'm', f: 'habits', r: 'o.' }, 'jupe': { g: 'f', f: 'habits', r: 'u.p' }, 'gant': { g: 'm', f: 'habits', r: 'an.' }, 'pull': { g: 'm', f: 'habits', r: 'u.l' },
    'botte': { g: 'f', r: 'o.t' }, 'ballon': { g: 'm', r: 'on.' }, 'lune': { g: 'f', r: 'u.n' }, 'étoile': { g: 'f', r: 'a.l' }, 'bateau': { g: 'm', r: 'o.' }, 'gâteau': { g: 'm', r: 'o.' }, 'trompette': { g: 'f', r: 'è.t' },
    'tambour': { g: 'm', r: 'ou.r' }, 'échelle': { g: 'f', r: 'è.l' }, 'sapin': { g: 'm', r: 'in.' }, 'maison': { g: 'f', r: 'on.' }, 'soleil': { g: 'm', r: 'è.y' }, 'fleur': { g: 'f', r: 'eu.r' },
    'cœur': { g: 'm', r: 'eu.r' }, 'nuage': { g: 'm', r: 'a.j' }, 'fromage': { g: 'm', r: 'a.j' }, 'voiture': { g: 'f', r: 'u.r' }, 'vélo': { g: 'm', r: 'o.' }, 'train': { g: 'm', r: 'in.' },
    'chaise': { g: 'f', r: 'è.z' }, 'chocolat': { g: 'm', r: 'a.' }
  };
  var TOUS = Object.keys(NOMS);
  var FAMILLES = ['animaux', 'fruits', 'habits'];
  var FAM = { animaux: { un: 'un animal', des: 'des animaux' }, fruits: { un: 'un fruit', des: 'des fruits' }, habits: { un: 'un habit', des: 'des habits' } };
  var SANS_PLURIEL = ['raisin', 'chocolat', 'fromage', 'soleil', 'lune'];           // on ne les montre pas « à plusieurs »
  function voyelle(m) { return /^[aeiouyéèêàâîôûœ]/i.test(m); }
  function plurielNom(m) { return /(s|x|z)$/.test(m) ? m : /(eau|eu)$/.test(m) || m === 'hibou' ? m + 'x' : m + 's'; }
  function un(m) { return (NOMS[m].g === 'm' ? 'un ' : 'une ') + m; }
  function le(m) { return (NOMS[m].g === 'm' ? 'le ' : 'la ') + m; }
  function son(m) { return NOMS[m].r.split('.')[0]; }
  var AVEC_LE = TOUS.filter(function (m) { return !voyelle(m); });
  var COMPTABLES = TOUS.filter(function (m) { return SANS_PLURIEL.indexOf(m) < 0; });
  function deFamille(f) { return TOUS.filter(function (m) { return NOMS[m].f === f; }); }

  // les contraires : dans un même groupe (taille, chaleur), deux mots ne sont jamais proposés ensemble ; la phrase d'exemple décrit les deux images
  var CONTRAIRES = [
    ['grand', 'petit', 'taille', 'Un grand lion, un petit lion.'], ['long', 'court', 'taille', 'Un long ruban, un ruban court.'], ['en haut', 'en bas', 'taille', 'La balle est en haut de l’échelle, ou bien en bas.'],
    ['jour', 'nuit', 'ciel', 'Le jour, on voit le soleil. La nuit, on voit la lune.'], ['chaud', 'froid', 'ciel', 'Le feu est chaud, la neige est froide.'],
    ['plein', 'vide', '', 'Le verre est plein de jus, ou bien vide.'], ['ouvert', 'fermé', '', 'La malle est ouverte, ou bien fermée.'], ['content', 'triste', '', 'Le clown content sourit, le clown triste pleure.']
  ];

  var Q4 = {
    unune: function (it) {
      var m = it.nom, masc = NOMS[m].g === 'm';
      return { style: 'mots', consigne: 'Un ou une ?', dire: 'Un, ou une ? … ' + m + '.', support: { img: m, mot: '… ' + m }, options: [{ t: 'un' }, { t: 'une' }], bonne: masc ? 0 : 1,
        aide: 'On dit : ' + un(m) + '. Comme : ' + (masc ? 'un garçon' : 'une fille') + '.', bilan: maj(un(m)) + ' !' };
    },
    lela: function (it) {
      var m = it.nom, masc = NOMS[m].g === 'm';
      return { style: 'mots', consigne: 'Le ou la ?', dire: 'Le, ou la ? … ' + m + '.', support: { img: m, mot: '… ' + m }, options: [{ t: 'le' }, { t: 'la' }], bonne: masc ? 0 : 1,
        aide: 'On dit : ' + le(m) + '. Comme : ' + (masc ? 'le garçon' : 'la fille') + '.', bilan: maj(le(m)) + ' !' };
    },
    plusieurs: function (it, rng) {
      var m = it.nom, masc = NOMS[m].g === 'm', n = 3 + Math.floor(rng() * 2), des = it.veut === 'des', mot = des ? 'des ' + plurielNom(m) : un(m);
      // la troisième image montre autre chose, en même nombre que ce qu'on cherche : il faut écouter le mot ET compter
      var x = pioche(COMPTABLES.filter(function (a) { return a !== m && NOMS[a].f !== NOMS[m].f; }), rng), motX = des ? 'des ' + plurielNom(x) : un(x);
      var o = melange([{ img: m, n: 1, nom: un(m), seul: true }, { img: m, n: n, nom: 'des ' + plurielNom(m) },
        { img: x, n: des ? n : 1, nom: motX, autre: true, aide: (des ? 'Ce sont ' : 'C’est ') + motX + '. Cherche : ' + mot + '.' }], rng);
      return { style: 'images', consigne: 'Touche : ' + mot + '.', support: { mot: mot, grand: true }, options: o, bonne: o.map(function (y) { return !y.autre && !!y.seul === !des; }).indexOf(true),
        aide: des ? g(maj(mot)) + ', c’est quand il y en a plusieurs.' : g(maj(mot)) + ', c’est quand il y en a ' + (masc ? 'un seul' : 'une seule') + '.', bilan: maj(mot) + ' !' };
    },
    // dans l'autre sens : le petit mot est donné, on cherche l'image qui va avec (une seule des trois est du bon genre)
    quelun: function (it, rng) {
      var m = it.nom, masc = NOMS[m].g === 'm', det = masc ? 'un' : 'une', autre = masc ? 'une' : 'un';
      var x = melange(TOUS.filter(function (a) { return NOMS[a].g !== NOMS[m].g; }), rng).slice(0, 2), o = melange([m].concat(x), rng);
      return { style: 'images', consigne: 'Touche ce qui va avec ' + g(det) + '.', dire: 'Touche ce qui va avec ' + det + '. ' + maj(det) + '… ' + o.join(', ') + ' ?', support: { mot: det + ' …', grand: true },
        options: o.map(function (y) { return { img: y, t: y }; }), bonne: o.indexOf(m),
        aide: 'On dit : ' + det + ' ' + m + '. Mais on dit : ' + autre + ' ' + x[0] + ' et ' + autre + ' ' + x[1] + '.', bilan: maj(det + ' ' + m) + ' !' };
    },
    quelle: function (it, rng) {
      var m = it.nom, masc = NOMS[m].g === 'm', det = masc ? 'le' : 'la', autre = masc ? 'la' : 'le';
      var x = melange(AVEC_LE.filter(function (a) { return NOMS[a].g !== NOMS[m].g; }), rng).slice(0, 2), o = melange([m].concat(x), rng);
      return { style: 'images', consigne: 'Touche ce qui va avec ' + g(det) + '.', dire: 'Touche ce qui va avec ' + det + '. ' + maj(det) + '… ' + o.join(', ') + ' ?', support: { mot: det + ' …', grand: true },
        options: o.map(function (y) { return { img: y, t: y }; }), bonne: o.indexOf(m),
        aide: 'On dit : ' + det + ' ' + m + '. Mais on dit : ' + autre + ' ' + x[0] + ' et ' + autre + ' ' + x[1] + '.', bilan: maj(det + ' ' + m) + ' !' };
    },
    familles: function (it) {
      var m = it.nom, f = NOMS[m].f;
      return { style: 'malles', consigne: 'Où va ' + le(m) + ' ?', dire: 'Où va ' + le(m) + ' ? Avec les animaux, les fruits, ou les habits ?', support: { img: m, mot: le(m) },
        options: FAMILLES.map(function (x) { return { malle: x, t: 'les ' + x }; }), bonne: FAMILLES.indexOf(f),
        aide: maj(le(m)) + ' est ' + FAM[f].un + '. On ' + (NOMS[m].g === 'm' ? 'le' : 'la') + ' range avec les ' + f + '.', bilan: maj(le(m)) + ' est ' + FAM[f].un + ' !' };
    },
    contraires: function (it, rng) {
      var paire = CONTRAIRES[it.p], mot = paire[it.sens], bon = paire[1 - it.sens], autres = [];
      CONTRAIRES.forEach(function (p, i) { if (i !== it.p && !(p[2] && p[2] === paire[2])) { autres.push(p[0]); autres.push(p[1]); } });
      var o = melange([bon].concat(melange(autres, rng).slice(0, 2)), rng).map(function (x) { return { img: 'c-' + x, t: x }; });
      return { style: 'images', consigne: 'Quel est le contraire ?', dire: 'Quel est le contraire de ' + g(mot) + ' ? ' + o.map(function (x) { return x.t; }).join(', ') + ' ?',
        support: { img: 'c-' + mot, mot: mot }, options: o, bonne: o.map(function (x) { return x.t; }).indexOf(bon),
        aide: 'Le contraire de ' + g(mot) + ', c’est ' + g(bon) + '. ' + paire[3], bilan: maj(mot) + ' et ' + bon + ' : des contraires !' };
    },
    intrus: function (it, rng) {
      var f = it.fam, trio = melange(deFamille(f), rng).slice(0, 3), x = it.nom, o = melange(trio.concat([x]), rng);
      var liste = maj(le(trio[0])) + ', ' + le(trio[1]) + ' et ' + le(trio[2]);
      return { style: 'images', consigne: 'Trouve l’intrus.', dire: 'Trouve l’intrus. ' + o.join(', ') + '.', support: null, options: o.map(function (m) { return { img: m, t: m }; }), bonne: o.indexOf(x),
        aide: liste + ' sont ' + FAM[f].des + '. ' + maj(le(x)) + ' est ' + FAM[NOMS[x].f].un + ' : c’est l’intrus.', bilan: maj(le(x)) + ' est ' + FAM[NOMS[x].f].un + ' : c’est l’intrus !' };
    },
    lelales: function (it, rng) {
      var m = it.nom, masc = NOMS[m].g === 'm', n = it.n > 1 ? 3 + Math.floor(rng() * 2) : 1, mot = n > 1 ? plurielNom(m) : m, bon = n > 1 ? 'les' : masc ? 'le' : 'la';
      return { style: 'mots', consigne: 'Le, la ou les ?', dire: 'Le, la, ou les ? Regarde bien l’image. … ' + m + '.', support: { img: m, n: n, mot: '… ' + mot }, options: [{ t: 'le' }, { t: 'la' }, { t: 'les' }], bonne: ['le', 'la', 'les'].indexOf(bon),
        aide: (n > 1 ? 'Il y a plusieurs ' + mot : 'Il y a ' + (masc ? 'un seul ' : 'une seule ') + m) + ' : on dit ' + g(bon + ' ' + mot) + '.', bilan: maj(bon + ' ' + mot) + ' !' };
    },
    rimes: function (it, rng) {
      var m = it.nom, ami = it.ami, autres = TOUS.filter(function (x) { return son(x) !== son(m); });
      var o = melange([ami].concat(melange(autres, rng).slice(0, 2)), rng);
      return { style: 'images', consigne: 'Qu’est-ce qui rime avec ' + g(m) + ' ?', dire: 'Qu’est-ce qui rime avec ' + m + ' ? ' + o.join(', ') + ' ?', support: { img: m, mot: m }, options: o.map(function (x) { return { img: x, t: x }; }), bonne: o.indexOf(ami),
        aide: 'Écoute la fin des mots : ' + g(m) + ', ' + g(ami) + '. C’est le même son : ça rime !', bilan: maj(m) + ', ' + ami + ' : ça rime !' };
    }
  };

  var B4 = {
    unune: function () { return TOUS.map(function (m) { return { k: 'unune', nom: m, c: NOMS[m].g }; }); },
    quelun: function () { return TOUS.map(function (m) { return { k: 'quelun', nom: m, c: NOMS[m].g }; }); },
    lela: function () { return AVEC_LE.map(function (m) { return { k: 'lela', nom: m, c: NOMS[m].g }; }); },
    quelle: function () { return AVEC_LE.map(function (m) { return { k: 'quelle', nom: m, c: NOMS[m].g }; }); },
    plusieurs: function () { var b = []; COMPTABLES.forEach(function (m) { ['un', 'des'].forEach(function (v) { b.push({ k: 'plusieurs', nom: m, veut: v, c: v }); }); }); return b; },
    familles: function () { return TOUS.filter(function (m) { return NOMS[m].f; }).map(function (m) { return { k: 'familles', nom: m, c: NOMS[m].f }; }); },
    contraires: function () { var b = []; CONTRAIRES.forEach(function (p, i) { b.push({ k: 'contraires', p: i, sens: 0, c: 'p' + i }); b.push({ k: 'contraires', p: i, sens: 1, c: 'p' + i }); }); return b; },
    intrus: function () {
      var b = [];
      FAMILLES.forEach(function (f) { TOUS.forEach(function (m) { if (NOMS[m].f && NOMS[m].f !== f) b.push({ k: 'intrus', fam: f, nom: m, c: f }); }); });
      return b;
    },
    lelales: function () {
      var b = [];
      AVEC_LE.forEach(function (m) { b.push({ k: 'lelales', nom: m, n: 1, c: NOMS[m].g }); if (SANS_PLURIEL.indexOf(m) < 0) b.push({ k: 'lelales', nom: m, n: 3, c: 'pl' }); });
      return b;
    },
    rimes: function () {
      var b = [];
      TOUS.forEach(function (m) { TOUS.forEach(function (a) { if (a !== m && NOMS[a].r === NOMS[m].r) b.push({ k: 'rimes', nom: m, ami: a, c: NOMS[m].r }); }); });
      return b;
    }
  };

  /* ───────────── 7 ans ───────────── */
  // Les phrases du cirque. Groupes séparés par « / » (S sujet, V verbe, C le reste) ; chaque mot porte sa nature :
  // D déterminant, N nom, A adjectif, V verbe (=infinitif), n nom qu'on ne demande pas, x autre mot, p ponctuation. Après # : l'image,
  // seulement quand un dessin montre vraiment quelque chose de la phrase. Aucun verbe n'est aussi un nom courant (pas de « porte », « marche », « joue »…).
  var PHRASES = [
    'S:Le|D petit|A clown|N / V:ramasse|V=ramasser / C:une|D balle|N rouge|A #balle',
    'S:Les|D acrobates|N / V:sautent|V=sauter / C:sur|x le|D grand|A trampoline|N',
    'S:La|D jongleuse|N / V:attrape|V=attraper / C:trois|x quilles|N dorées|A #quilles',
    'S:Un|D lion|N courageux|A / V:traverse|V=traverser / C:le|D cerceau|N #lion',
    'C:Ce|D soir|n ,|p / S:la|D fanfare|N / V:donne|V=donner / C:un|D concert|N joyeux|A #trompette',
    'S:Les|D chevaux|N blancs|A / V:galopent|V=galoper / C:autour|x de|x la|D piste|N',
    'S:Le|D magicien|N / V:trouve|V=trouver / C:un|D lapin|N blanc|A / C:dans|x son|D chapeau|N #lapin',
    'C:Sur|x la|D piste|N ,|p / S:deux|x otaries|N / V:jonglent|V=jongler / C:avec|x un|D ballon|N #ballon',
    'S:La|D funambule|N / V:grimpe|V=grimper / C:sur|x une|D longue|A échelle|N #échelle',
    'S:Les|D enfants|N / V:applaudissent|V=applaudir / C:les|D artistes|N',
    'S:Un|D énorme|A éléphant|N / V:soulève|V=soulever / C:une|D petite|A souris|N #souris',
    'C:Chaque|x soir|n ,|p / S:le|D public|N / V:remplit|V=remplir / C:le|D chapiteau|N #chapiteau',
    'S:Mon|D cousin|N / V:adore|V=adorer / C:les|D clowns|N drôles|A #clown',
    'S:La|D trapéziste|N / V:enfile|V=enfiler / C:un|D costume|N brillant|A',
    'S:Les|D musiciens|N / V:préparent|V=préparer / C:leurs|D instruments|N #tambour',
    'C:Dans|x la|D cage|N ,|p / S:le|D tigre|N / V:dort|V=dormir / C:tranquillement|x #tigre',
    'S:Une|D jolie|A écuyère|N / V:salue|V=saluer / C:le|D public|N',
    'S:Le|D vieux|A dompteur|N / V:nourrit|V=nourrir / C:son|D lion|N #lion',
    'C:Après|x le|D spectacle|N ,|p / S:les|D artistes|N fatigués|A / V:rangent|V=ranger / C:le|D matériel|N',
    'S:Ma|D sœur|N / V:dessine|V=dessiner / C:un|D chapiteau|N rouge|A #chapiteau'
  ];
  function lire(brut) {
    var img = brut.split(' #')[1] || '', groupes = brut.split(' #')[0].split(' / ').map(function (gr) {
      return { role: gr.charAt(0), mots: gr.slice(2).split(' ').map(function (w) { var a = w.split('|'), b = a[1].split('='); return { t: a[0], nat: b[0], inf: b[1] }; }) };
    });
    return { img: img, groupes: groupes };
  }
  var LUES = PHRASES.map(lire);
  var NATURES = ['N', 'V', 'A', 'D'], NOM_NATURE = { N: 'nom', V: 'verbe', A: 'adjectif', D: 'déterminant' };
  function aPlat(ph) { var m = []; ph.groupes.forEach(function (gr, gi) { gr.mots.forEach(function (w) { m.push({ t: w.t, nat: w.nat, inf: w.inf, gi: gi }); }); }); return m; }
  function texteGroupe(gr) { return gr.mots.filter(function (w) { return w.nat !== 'p'; }).map(function (w) { return w.t; }).join(' '); }
  function nomDuGroupe(ph, mots, i) {      // le nom qu'accompagne le déterminant ou l'adjectif numéro i
    var j;
    if (mots[i].nat === 'D') { for (j = i + 1; j < mots.length; j++) if (mots[j].gi === mots[i].gi && /^[Nn]$/.test(mots[j].nat)) return mots[j].t; }
    for (j = 0; j < mots.length; j++) if (mots[j].gi === mots[i].gi && /^[Nn]$/.test(mots[j].nat)) return mots[j].t;
    return '';
  }

  // présent des verbes en -er
  var FINS = ['e', 'es', 'e', 'ons', 'ez', 'ent'];
  function present(inf, p) { return inf.slice(0, -2) + FINS[p]; }
  var ETRE = ['suis', 'es', 'est', 'sommes', 'êtes', 'sont'], AVOIR = ['ai', 'as', 'a', 'avons', 'avez', 'ont'];
  var PRONOM = ['je', 'tu', 'il', 'nous', 'vous', 'ils'];
  var SUJETS = [
    { t: 'Je', p: 0 }, { t: 'Tu', p: 1 }, { t: 'Il', p: 2 }, { t: 'Elle', p: 2 }, { t: 'Nous', p: 3 }, { t: 'Vous', p: 4 }, { t: 'Ils', p: 5 }, { t: 'Elles', p: 5 },
    { t: 'Le clown', p: 2, comme: 'il' }, { t: 'La jongleuse', p: 2, comme: 'elle' }, { t: 'Les clowns', p: 5, comme: 'ils' }, { t: 'Les danseuses', p: 5, comme: 'elles' },
    { t: 'Léa et Tom', p: 5, comme: 'ils' }, { t: 'Mon frère et moi', p: 3, comme: 'nous' }
  ];
  var VERBES_ER = [
    ['chanter', 'une chanson'], ['danser', 'sur la piste'], ['sauter', 'très haut'], ['jongler', 'avec trois balles'], ['marcher', 'sur un fil'], ['regarder', 'le spectacle'],
    ['tomber', 'sur le tapis'], ['jouer', 'du tambour'], ['crier', 'de joie'], ['saluer', 'le public'], ['monter', 'sur le podium'], ['porter', 'un grand chapeau'],
    ['tourner', 'autour de la piste'], ['préparer', 'un numéro'], ['aimer', 'le cirque'], ['écouter', 'la fanfare'], ['arriver', 'sous le chapiteau'], ['entrer', 'en piste']
  ];
  var TERMINAISON = ['-e', '-es', '-e', '-ons', '-ez', '-ent'];
  // Les illustrations des exercices de 7 ans : un dessin seulement quand il montre le mot ou la phrase (sinon, pas d'image).
  var IMG_NOM = { clown: 'clown', lion: 'lion', balle: 'balle', tigre: 'tigre', trompette: 'trompette', chapeau: 'chapeau', cerceau: 'cerceau', chapiteau: 'chapiteau', 'gâteau': 'gâteau', souris: 'souris', chat: 'chat' };
  var IMG_SUITE = { 'du tambour': 'tambour', 'un grand chapeau': 'chapeau', 'le cirque': 'chapiteau', 'la fanfare': 'trompette', 'sous le chapiteau': 'chapiteau', 'au cirque': 'chapiteau', 'un billet': 'billet', 'peur du tigre': 'tigre' };
  var IMG_PHRASE = {
    'Où est passé le lapin du magicien': 'lapin', 'Combien de balles lance le jongleur': 'balle', 'Est-ce que tu aimes les clowns': 'clown', 'Pourquoi le clown pleure-t-il': 'c-triste', 'Qui a caché mon chapeau': 'chapeau',
    'Comme ce tigre est grand': 'tigre', 'Comme ce clown est drôle': 'clown', 'Que ce chapiteau est beau': 'chapiteau',
    'J’habite sous le grand chapiteau': 'chapiteau', 'Je range mon chapeau dans la malle': 'chapeau',
    'Le jongleur lance des balles': 'balle', 'Dans la ménagerie, il y a des lions': 'lion', 'Le clown porte un nez rouge': 'clown', 'La fanfare a un tambour': 'tambour', 'Au cirque, on voit des clowns': 'chapiteau'
  };
  function sujetEtVerbe(s, forme) { return s.t === 'Je' && voyelle(forme) ? 'j’' + forme : (s.comme ? s.t : s.t.toLowerCase()) + ' ' + forme; }
  function debut(s, forme) { return s.t === 'Je' && voyelle(forme) ? 'J’' : s.t; }

  var ETRE_SUITES = ['sur la piste', 'en retard', 'dans les gradins', 'sous le chapiteau', 'au cirque', 'à l’heure'];
  var AVOIR_SUITES = [['un billet', false], ['faim', true], ['de la chance', true], ['un grand chapeau', false], ['peur du tigre', true], ['une idée', false]];   // true : impossible avec être
  var SUJETS_EA = SUJETS.filter(function (s) { return ['La jongleuse', 'Les danseuses', 'Léa et Tom'].indexOf(s.t) < 0; });

  // pluriel des noms
  var PLURIELS = [
    ['clown', 'm', 's'], ['lion', 'm', 's'], ['balle', 'f', 's'], ['tigre', 'm', 's'], ['jongleur', 'm', 's'], ['musicien', 'm', 's'], ['piste', 'f', 's'], ['trompette', 'f', 's'],
    ['chapeau', 'm', 'eau'], ['cerceau', 'm', 'eau'], ['chapiteau', 'm', 'eau'], ['drapeau', 'm', 'eau'], ['gâteau', 'm', 'eau'], ['rideau', 'm', 'eau'],
    ['cheval', 'm', 'al'], ['animal', 'm', 'al'], ['journal', 'm', 'al'], ['bocal', 'm', 'al'],
    ['souris', 'f', 'inv'], ['nez', 'm', 'inv'], ['tapis', 'm', 'inv'], ['prix', 'm', 'inv'],
    ['jeu', 'm', 'eu'], ['cheveu', 'm', 'eu'], ['feu', 'm', 'eu']
  ];
  function pluriel7(nom, regle) { return regle === 'inv' ? nom : regle === 'al' ? nom.slice(0, -2) + 'aux' : regle === 'eau' || regle === 'eu' ? nom + 'x' : nom + 's'; }
  function fauxPluriels(nom, regle) {
    if (regle === 's') return [nom + 'x', nom];
    if (regle === 'eau' || regle === 'eu') return [nom + 's', nom];
    if (regle === 'al') return [nom + 's', nom.slice(0, -1) + 'us'];
    return [nom + 'es', nom + 's'];
  }
  var REGLE_PLURIEL = {
    s: 'Le plus souvent, on ajoute un s au pluriel', eau: 'Les noms en -eau prennent un x au pluriel', eu: 'La plupart des noms en -eu prennent un x au pluriel',
    al: 'La plupart des noms en -al font leur pluriel en -aux', inv: 'Un nom qui se termine déjà par s, x ou z ne change pas au pluriel'
  };
  // « ___ clowns saluent le public. » : le nom, sa règle, son genre, le verbe en -er, la suite
  var ACCORDS_SV = [
    ['clown', 'm', 's', 'saluer', 'le public'], ['tigre', 'm', 's', 'sauter', 'dans le cerceau'], ['cheval', 'm', 'al', 'galoper', 'sur la piste'], ['balle', 'f', 's', 'rouler', 'sur le tapis'],
    ['drapeau', 'm', 'eau', 'flotter', 'au vent'], ['chapeau', 'm', 'eau', 'tomber', 'par terre'], ['danseuse', 'f', 's', 'tourner', 'sur la piste'], ['musicien', 'm', 's', 'jouer', 'du tambour'],
    ['souris', 'f', 'inv', 'trotter', 'sous les gradins'], ['lumière', 'f', 's', 'briller', 'dans la nuit'], ['jongleur', 'm', 's', 'lancer', 'des balles'], ['trapéziste', 'f', 's', 'voler', 'dans les airs']
  ];

  // féminin des noms : masculin, féminin, deux formes fausses, la règle
  var FEMININS = [
    ['lion', 'lionne', ['lione', 'lionesse'], 'onne'], ['chien', 'chienne', ['chiene', 'chienesse'], 'ienne'], ['magicien', 'magicienne', ['magiciene', 'magicieuse'], 'ienne'],
    ['musicien', 'musicienne', ['musiciene', 'musicieuse'], 'ienne'], ['chat', 'chatte', ['chate', 'chatesse'], 'tte'], ['danseur', 'danseuse', ['danseure', 'danseurice'], 'euse'],
    ['jongleur', 'jongleuse', ['jongleure', 'jongleurice'], 'euse'], ['chanteur', 'chanteuse', ['chanteure', 'chantrice'], 'euse'], ['acteur', 'actrice', ['acteuse', 'acteure'], 'trice'],
    ['directeur', 'directrice', ['directeuse', 'directeure'], 'trice'], ['spectateur', 'spectatrice', ['spectateuse', 'spectateure'], 'trice'], ['ami', 'amie', ['amis', 'amiesse'], 'e'],
    ['voisin', 'voisine', ['voisinne', 'voisinesse'], 'e'], ['cousin', 'cousine', ['cousinne', 'cousinesse'], 'e'], ['marchand', 'marchande', ['marchandesse', 'marchandine'], 'e'],
    ['boulanger', 'boulangère', ['boulangere', 'boulangeuse'], 'ère'], ['cavalier', 'cavalière', ['cavaliere', 'cavalieuse'], 'ère'], ['écuyer', 'écuyère', ['écuyere', 'écuyeuse'], 'ère'],
    ['prince', 'princesse', ['princeuse', 'princine'], 'esse'], ['tigre', 'tigresse', ['tigrette', 'tigreuse'], 'esse']
  ];
  var REGLE_FEMININ = {
    onne: 'Au féminin, « lion » double son n et prend un e', ienne: 'Les noms en -ien font leur féminin en -ienne', tte: 'Au féminin, « chat » double son t et prend un e',
    euse: 'Beaucoup de noms en -eur font leur féminin en -euse', trice: 'Beaucoup de noms en -teur font leur féminin en -trice', e: 'Souvent, on ajoute un e pour former le féminin',
    'ère': 'Les noms en -er font leur féminin en -ère', esse: 'Quelques noms font leur féminin en -esse'
  };

  // accords dans le groupe nominal : avant le trou, après, le nom, genre, nombre, adjectifs possibles, image (seulement si aucun des
  // adjectifs ne la contredit : pas de chapeau bleu à côté de « un chapeau vert »)
  var IRREGULIERS = { long: 'longue', blanc: 'blanche' };
  function accorde(adj, genre, nombre) { var f = genre === 'f' ? (IRREGULIERS[adj] || adj + 'e') : adj; return nombre === 'p' ? f + 's' : f; }
  var GN = [
    ['Le clown porte un chapeau', '.', 'chapeau', 'm', 's', ['pointu', 'vert', 'noir', 'rond'], ''],
    ['La danseuse a une robe', '.', 'robe', 'f', 's', ['bleu', 'vert', 'doré', 'long', 'blanc'], ''],
    ['Les acrobates ont des costumes', '.', 'costumes', 'm', 'p', ['brillant', 'bleu', 'doré', 'rayé'], ''],
    ['Le jongleur lance des balles', '.', 'balles', 'f', 'p', ['vert', 'bleu', 'rond', 'doré'], ''],
    ['Voici une', 'souris.', 'souris', 'f', 's', ['petit', 'joli'], 'souris'],
    ['Regarde les', 'éléphants !', 'éléphants', 'm', 'p', ['grand', 'petit'], ''],
    ['Le magicien a une', 'baguette.', 'baguette', 'f', 's', ['petit', 'joli', 'grand', 'long'], 'baguette'],
    ['Les chevaux', 'galopent.', 'chevaux', 'm', 'p', ['blanc', 'noir'], ''],
    ['Le dompteur a des bottes', '.', 'bottes', 'f', 'p', ['noir', 'brillant', 'pointu'], ''],
    ['Un', 'tigre saute dans le cerceau.', 'tigre', 'm', 's', ['grand', 'petit', 'joli'], 'tigre'],
    ['Les', 'filles applaudissent.', 'filles', 'f', 'p', ['petit', 'grand'], ''],
    ['Le clown a des chaussures', '.', 'chaussures', 'f', 'p', ['vert', 'bleu', 'géant', 'pointu', 'long'], ''],
    ['Elle tient un ballon', '.', 'ballon', 'm', 's', ['rond', 'bleu', 'vert', 'géant'], ''],
    ['Les otaries jonglent avec des ballons', '.', 'ballons', 'm', 'p', ['rond', 'bleu', 'rayé'], ''],
    ['Une étoile', 'décore le chapiteau.', 'étoile', 'f', 's', ['doré', 'géant', 'brillant'], 'étoile'],
    ['La trapéziste porte une cape', '.', 'cape', 'f', 's', ['vert', 'noir', 'doré', 'brillant', 'long'], '']
  ];
  var GENRE_NOMBRE = { ms: 'masculin singulier', fs: 'féminin singulier', mp: 'masculin pluriel', fp: 'féminin pluriel' };

  // passé, présent, futur : la phrase, le verbe conjugué, l'indice de temps s'il y en a un
  var TEMPS = {
    'passé': [
      ['Hier, le clown a glissé sur une peau de banane.', 'a glissé', 'hier', 'banane'], ['La semaine dernière, nous avons vu un beau spectacle.', 'avons vu', 'la semaine dernière'],
      ['Autrefois, le cirque voyageait en roulotte.', 'voyageait', 'autrefois'], ['Hier soir, les lions ont rugi très fort.', 'ont rugi', 'hier soir', 'lion'],
      ['L’année dernière, j’ai appris à jongler.', 'ai appris', 'l’année dernière', 'quilles'], ['Il y a longtemps, mon grand-père était acrobate.', 'était', 'il y a longtemps'],
      ['Le magicien a caché un lapin dans son chapeau.', 'a caché', '', 'lapin'], ['Les enfants ont beaucoup ri.', 'ont ri', '']
    ],
    'présent': [
      ['En ce moment, la trapéziste s’élance dans les airs.', 's’élance', 'en ce moment'], ['Maintenant, le public applaudit.', 'applaudit', 'maintenant'],
      ['Aujourd’hui, le chapiteau est plein.', 'est', 'aujourd’hui', 'chapiteau'], ['Les clowns font des grimaces.', 'font', '', 'clown'], ['Le dompteur ouvre la cage.', 'ouvre', ''],
      ['Nous sommes au premier rang.', 'sommes', ''], ['Tu manges une barbe à papa.', 'manges', ''], ['En ce moment, les musiciens jouent une marche.', 'jouent', 'en ce moment', 'trompette']
    ],
    'futur': [
      ['Demain, le cirque partira dans une autre ville.', 'partira', 'demain', 'chapiteau'], ['Bientôt, les acrobates entreront en piste.', 'entreront', 'bientôt'],
      ['La semaine prochaine, nous irons au cirque.', 'irons', 'la semaine prochaine', 'chapiteau'], ['Plus tard, je serai funambule.', 'serai', 'plus tard'],
      ['Dans une heure, le spectacle commencera.', 'commencera', 'dans une heure'], ['Le magicien sortira un lapin de son chapeau.', 'sortira', '', 'lapin'],
      ['Les musiciens joueront un dernier morceau.', 'joueront', '', 'tambour'], ['Tu verras de beaux numéros.', 'verras', '']
    ]
  };
  var LES_TEMPS = ['passé', 'présent', 'futur'];
  var SUR_LE_TEMPS = { 'passé': 'cela s’est déjà passé', 'présent': 'cela se passe maintenant', 'futur': 'cela arrivera plus tard' };

  // ponctuation
  var SIGNES = { '.': 'point', '?': 'point d’interrogation', '!': 'point d’exclamation', ',': 'virgule' };
  // Chaque phrase n'accepte qu'un seul des signes proposés : les questions portent un mot interrogatif ou une inversion ; les exclamations
  // commencent par « Comme » ou « Que » (jamais par « Quel », qui peut aussi poser une question) ; les phrases qui racontent sont dites
  // par Capucine à la première personne (on ne se demande pas à soi-même comment on s'appelle).
  var FINS_DE_PHRASE = {
    '?': ['Où est passé le lapin du magicien', 'Combien de balles lance le jongleur', 'Est-ce que tu aimes les clowns', 'Veux-tu une barbe à papa', 'Pourquoi le clown pleure-t-il',
      'À quelle heure commence le spectacle', 'Qui a caché mon chapeau', 'Comment s’appelle la funambule', 'Quel numéro préfères-tu'],
    '!': ['Comme ce tigre est grand', 'Que cette acrobate est souple', 'Comme ce clown est drôle', 'Que ce chapiteau est beau', 'Comme les trapézistes volent haut', 'Oh, comme c’est beau'],
    '.': ['Je m’appelle Capucine', 'J’habite sous le grand chapiteau', 'Je range mon chapeau dans la malle', 'Je vais te présenter les artistes', 'Aujourd’hui, je porte ma veste rouge',
      'Je prépare le spectacle avec mes amis']
  };
  var AUTRES_SIGNES = { '?': ['.', '!'], '!': ['?', ','], '.': ['?', ','] };        // le point et le point d'exclamation ne sont jamais en concurrence
  var AIDE_SIGNE = {
    '?': 'C’est une question : elle se termine par un point d’interrogation.', '!': 'On s’exclame, on admire : la phrase se termine par un point d’exclamation.',
    '.': 'Capucine raconte quelque chose, sans poser de question : la phrase se termine par un point.'
  };
  var LISTES = [
    ['Le jongleur lance des balles', 'des quilles et des anneaux.'], ['Dans la ménagerie, il y a des lions', 'des tigres et des chevaux.'],
    ['Le clown porte un nez rouge', 'un grand chapeau et de longues chaussures.'], ['La fanfare a un tambour', 'une trompette et un tuba.'],
    ['Au cirque, on voit des clowns', 'des acrobates et des magiciens.']
  ];
  var BIEN_ECRITES = ['Le lion dort dans sa cage.', 'La fanfare joue très fort.', 'Les clowns arrivent sur la piste.', 'Un acrobate salue le public.', 'Ma sœur adore le cirque.', 'Le rideau rouge se lève.'];

  var Q7 = {
    signe: function (it, rng) {
      var o = melange([it.signe].concat(AUTRES_SIGNES[it.signe]), rng).map(function (s) { return { t: s, nom: SIGNES[s] }; });
      return { style: 'signes', consigne: 'Quel signe termine cette phrase ?', support: { avant: it.phrase, apres: '', serre: true, img: IMG_PHRASE[it.phrase] }, options: o, bonne: o.map(function (x) { return x.t; }).indexOf(it.signe),
        aide: AIDE_SIGNE[it.signe], bilan: it.phrase + (it.signe === '.' ? '' : ' ') + it.signe };
    },
    virgule: function (it, rng) {
      var o = melange([',', '.', '?'], rng).map(function (s) { return { t: s, nom: SIGNES[s] }; });
      return { style: 'signes', consigne: 'Quel signe manque dans cette phrase ?', support: { avant: it.avant, apres: it.apres, serre: true, img: IMG_PHRASE[it.avant] }, options: o, bonne: o.map(function (x) { return x.t; }).indexOf(','),
        aide: 'Dans une liste, on sépare les mots par une virgule. Devant le dernier, on écrit « et ».', bilan: it.avant + ', ' + it.apres };
    },
    majuscule: function (it, rng) {
      var p = it.phrase, o = melange([p, p.charAt(0).toLowerCase() + p.slice(1), p.slice(0, -1)], rng);
      return { style: 'phrases', consigne: 'Quelle phrase est bien écrite ?', support: { phrase: [{ t: 'Une seule de ces phrases est écrite sans erreur.' }] }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(p),
        aide: 'Une phrase commence par une majuscule et se termine par un point.', bilan: 'Une majuscule au début, un point à la fin : ' + p };
    },
    nature: function (it) {
      var ph = LUES[it.ph], mots = aPlat(ph), w = mots[it.i], aide;
      if (w.nat === 'N') aide = g(w.t) + ' est un nom : il désigne une personne, un animal ou une chose.';
      else if (w.nat === 'V') aide = g(w.t) + ' est un verbe : il dit ce que fait le sujet. C’est le verbe ' + w.inf + '.';
      else if (w.nat === 'A') aide = g(w.t) + ' est un adjectif : il dit comment est le nom ' + g(nomDuGroupe(ph, mots, it.i)) + '.';
      else aide = g(w.t) + ' est un déterminant : ce petit mot accompagne le nom ' + g(nomDuGroupe(ph, mots, it.i)) + '.';
      return { style: 'mots', consigne: 'Le mot en couleur est un…', support: { phrase: mots.map(function (m, j) { return { t: m.t, p: m.nat === 'p', vif: j === it.i }; }).concat([{ t: '.', p: true }]), img: ph.img },
        options: NATURES.map(function (n) { return { t: NOM_NATURE[n] }; }), bonne: NATURES.indexOf(w.nat), aide: aide, bilan: g(w.t) + ' est un ' + NOM_NATURE[w.nat] + '.' };
    },
    verbe: function (it) {
      var ph = LUES[it.ph], mots = aPlat(ph), o = [], bonne = -1, v;
      mots.forEach(function (m) { if (m.nat === 'p') o[o.length - 1].apres = m.t; else { if (m.nat === 'V') { bonne = o.length; v = m; } o.push({ t: m.t }); } });
      return { forme: 'tuiles', consigne: 'Touche le verbe.', support: { img: ph.img }, options: o, bonne: bonne,
        aide: 'Le verbe dit ce que fait le sujet. Ici, c’est ' + g(v.t) + ' : le verbe ' + v.inf + '.', bilan: g(v.t) + ' : c’est le verbe ' + v.inf + '.' };
    },
    sujet: function (it) {
      var ph = LUES[it.ph], o = [], bonne = -1, s, v;
      ph.groupes.forEach(function (gr) {
        var virgule = gr.mots.some(function (w) { return w.nat === 'p'; });
        if (gr.role === 'S') { bonne = o.length; s = texteGroupe(gr); }
        if (gr.role === 'V') v = texteGroupe(gr);
        o.push({ t: texteGroupe(gr), apres: virgule ? ',' : '' });
      });
      return { forme: 'tuiles', consigne: 'Touche le sujet du verbe.', support: { img: ph.img }, options: o, bonne: bonne,
        aide: 'Pour trouver le sujet, pose la question « Qui est-ce qui… ? » devant le verbe ' + g(v) + '. Réponse : ' + g(s.charAt(0).toLowerCase() + s.slice(1)) + '.',
        bilan: g(s) + ' : c’est le sujet du verbe ' + g(v) + '.' };
    },
    feminin: function (it, rng) {
      var f = FEMININS[it.i], o = melange([f[1]].concat(f[2]), rng);
      return { style: 'mots', consigne: 'Quel est le féminin ?', support: { paire: ['un ' + f[0], 'une'], img: IMG_NOM[f[0]] }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(f[1]),
        aide: REGLE_FEMININ[f[3]] + ' : un ' + f[0] + ', une ' + f[1] + '.', bilan: 'Un ' + f[0] + ', une ' + f[1] + '.' };
    },
    pluriel: function (it, rng) {
      var p = PLURIELS[it.i], bon = pluriel7(p[0], p[2]), o = melange([bon].concat(fauxPluriels(p[0], p[2])), rng), det = p[1] === 'm' ? 'un ' : 'une ';
      return { style: 'mots', consigne: 'Quel est le pluriel ?', support: { paire: [det + p[0], 'des'], img: IMG_NOM[p[0]] }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(bon),
        aide: REGLE_PLURIEL[p[2]] + ' : ' + det + p[0] + ', des ' + bon + '.', bilan: maj(det) + p[0] + ', des ' + bon + '.' };
    },
    determinant: function (it, rng) {
      var a = ACCORDS_SV[it.i], pl = it.n === 'p', nom = pl ? pluriel7(a[0], a[2]) : a[0], verbe = present(a[3], pl ? 5 : 2), sg = a[1] === 'm' ? 'Le' : 'La';
      var bon = pl ? 'Les' : sg, o = melange(pl ? ['Les', sg, a[1] === 'm' ? 'Un' : 'Une'] : [sg, 'Les', 'Des'], rng), aide;
      if (pl) aide = 'Le verbe ' + g(verbe) + ' se termine par -ent' + (a[2] === 'inv' ? '' : ' et le nom ' + g(nom) + ' porte la marque du pluriel') + ' : il y en a plusieurs. On écrit ' + g('Les ' + nom) + '.';
      else aide = 'Le verbe ' + g(verbe) + ' est au singulier' + (a[2] === 'inv' ? '' : ' et le nom ' + g(nom) + ' aussi') + ' : il n’y en a qu’' + (a[1] === 'm' ? 'un' : 'une') + '. On écrit ' + g(sg + ' ' + nom) + '.';
      return { style: 'mots', consigne: 'Quel mot commence la phrase ?', support: { avant: '', apres: nom + ' ' + verbe + ' ' + a[4] + '.', img: IMG_NOM[a[0]] }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(bon),
        aide: aide, bilan: bon + ' ' + nom + ' ' + verbe + ' ' + a[4] + '.' };
    },
    accord: function (it, rng) {
      var t = GN[it.i], adj = it.adj, bon = accorde(adj, t[3], t[4]);
      var o = melange([accorde(adj, 'm', 's'), accorde(adj, 'f', 's'), accorde(adj, 'm', 'p'), accorde(adj, 'f', 'p')], rng);
      return { style: 'mots', consigne: 'Choisis le bon accord.', support: { avant: t[0], apres: t[1], img: t[6] }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(bon),
        aide: 'L’adjectif s’accorde avec le nom ' + g(t[2]) + ' : ' + GENRE_NOMBRE[t[3] + t[4]] + '. On écrit ' + g(bon) + '.', bilan: (t[0] + ' ' + bon + (/^[.!]/.test(t[1]) ? '' : ' ') + t[1]).replace(/ !$/, ' !') };
    },
    present: function (it, rng) {
      var s = SUJETS[it.s], v = VERBES_ER[it.v], bon = present(v[0], s.p), formes = [], p;
      for (p = 0; p < 6; p++) if (formes.indexOf(present(v[0], p)) < 0) formes.push(present(v[0], p));
      var o = melange([bon].concat(melange(formes.filter(function (f) { return f !== bon; }), rng).slice(0, 3)), rng);
      var regle = s.comme ? g(s.t) + ', c’est comme ' + g(s.comme) + ' : le verbe se termine par ' + TERMINAISON[s.p] + '.' : 'Avec ' + g(s.t.toLowerCase()) + ', un verbe en -er se termine par ' + TERMINAISON[s.p] + '.';
      var dit = maj(sujetEtVerbe(s, bon)) + ' ' + v[1] + '.';
      return { style: 'mots', consigne: 'Conjugue au présent.', support: { avant: debut(s, bon), apres: v[1] + '.', note: 'verbe ' + v[0], img: IMG_SUITE[v[1]] }, options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(bon),
        aide: regle + ' ' + dit, bilan: dit };
    },
    etreavoir: function (it, rng) {
      var s = SUJETS_EA[it.s], etre = it.verbe === 'être', T = etre ? ETRE : AVOIR, U = etre ? AVOIR : ETRE, bon = T[s.p], suite = it.suite, o, autres, p;
      if (it.mixte) {
        p = (s.p + 1 + Math.floor(rng() * 5)) % 6;
        o = melange([bon, U[s.p], T[p], U[p]], rng);
      } else {
        autres = melange(T.filter(function (f) { return f !== bon; }), rng).slice(0, 3);
        o = melange([bon].concat(autres), rng);
      }
      var conj = etre ? 'je suis, tu es, il est, nous sommes, vous êtes, ils sont' : 'j’ai, tu as, il a, nous avons, vous avez, ils ont';
      var dit = maj(sujetEtVerbe(s, bon)) + ' ' + suite + '.';
      var aide = (it.mixte ? (etre ? 'Pour dire où l’on est ou comment l’on est, il faut le verbe être. ' : 'On dit ' + g('avoir ' + suite) + ' : il faut le verbe avoir. ') : '') +
        (s.comme ? g(s.t) + ', c’est comme ' + g(s.comme) + '. ' : '') + 'Le verbe ' + it.verbe + ' : ' + conj + '. ' + dit;
      return { style: 'mots', consigne: it.mixte ? 'Être ou avoir ? Choisis la bonne forme.' : 'Choisis la bonne forme.', support: { avant: debut(s, bon), apres: suite + '.', note: it.mixte ? 'être ou avoir' : 'verbe ' + it.verbe, img: IMG_SUITE[suite] },
        options: o.map(function (x) { return { t: x }; }), bonne: o.indexOf(bon), aide: aide, bilan: dit };
    },
    temps: function (it) {
      var e = TEMPS[it.t][it.i];
      return { style: 'mots', consigne: 'Passé, présent ou futur ?', support: { phrase: [{ t: e[0] }], img: e[3] }, options: LES_TEMPS.map(function (x) { return { t: x }; }), bonne: LES_TEMPS.indexOf(it.t),
        aide: 'Le verbe ' + g(e[1]) + ' est au ' + it.t + ' : ' + SUR_LE_TEMPS[it.t] + '.' + (e[2] ? ' L’indice ' + g(e[2]) + ' le montre aussi.' : ''), bilan: maj(SUR_LE_TEMPS[it.t]) + ' : c’est le ' + it.t + '.' };
    }
  };

  var B7 = {
    ponctuation: function () {
      var b = [];
      ['?', '!', '.'].forEach(function (s) { FINS_DE_PHRASE[s].forEach(function (p) { b.push({ k: 'signe', signe: s, phrase: p, c: s }); }); });
      LISTES.forEach(function (l) { b.push({ k: 'virgule', avant: l[0], apres: l[1], c: ',' }); });
      BIEN_ECRITES.forEach(function (p) { b.push({ k: 'majuscule', phrase: p, c: 'M' }); });
      return b;
    },
    natures: function () {
      var b = [];
      LUES.forEach(function (ph, i) { aPlat(ph).forEach(function (w, j) { if (NATURES.indexOf(w.nat) >= 0) b.push({ k: 'nature', ph: i, i: j, c: w.nat }); }); });
      return b;
    },
    verbe: function () { return LUES.map(function (ph, i) { return { k: 'verbe', ph: i, c: ph.groupes[0].role }; }); },
    sujet: function () { return LUES.map(function (ph, i) { return { k: 'sujet', ph: i, c: ph.groupes[0].role }; }); },
    feminin: function () { return FEMININS.map(function (f, i) { return { k: 'feminin', i: i, c: f[3] }; }); },
    pluriel: function () {
      var b = PLURIELS.map(function (p, i) { return { k: 'pluriel', i: i, c: p[2] }; });
      ACCORDS_SV.forEach(function (a, i) { b.push({ k: 'determinant', i: i, n: 's', c: 'ds' }); b.push({ k: 'determinant', i: i, n: 'p', c: 'dp' }); });
      return b;
    },
    accords: function () { var b = []; GN.forEach(function (t, i) { t[5].forEach(function (a) { b.push({ k: 'accord', i: i, adj: a, c: t[3] + t[4] }); }); }); return b; },
    present: function () {
      var b = [];
      SUJETS.forEach(function (s, i) { VERBES_ER.forEach(function (v, j) { b.push({ k: 'present', s: i, v: j, c: 'p' + s.p + (s.comme ? 'g' : '') }); }); });
      return b;
    },
    etreavoir: function () {
      var b = [];
      SUJETS_EA.forEach(function (s, i) {
        ETRE_SUITES.forEach(function (x) { b.push({ k: 'etreavoir', s: i, verbe: 'être', suite: x, c: 'e' + s.p }); if (s.t !== 'Je') b.push({ k: 'etreavoir', s: i, verbe: 'être', suite: x, mixte: true, c: 'm' + s.p }); });
        AVOIR_SUITES.forEach(function (x) { b.push({ k: 'etreavoir', s: i, verbe: 'avoir', suite: x[0], c: 'a' + s.p }); if (x[1] && s.t !== 'Je') b.push({ k: 'etreavoir', s: i, verbe: 'avoir', suite: x[0], mixte: true, c: 'm' + s.p }); });
      });
      return b;
    },
    temps: function () { var b = []; LES_TEMPS.forEach(function (t) { TEMPS[t].forEach(function (e, i) { b.push({ k: 'temps', t: t, i: i, c: t + (e[2] ? '+' : '') }); }); }); return b; }
  };

  /* ───────────── les missions ───────────── */
  // retenir : la règle que l'enfant emporte, dite et affichée à la fin du numéro
  function mission(age, id, titre, sous, icone, base, retenir) {
    var m = { age: age, id: id, titre: titre, sous: sous, icone: icone, base: base, retenir: retenir };
    m.tirage = function (rng, n) { return equilibre(base(), n, rng); };
    return m;
  }
  // deux sortes d'exercices : un tiers de « un ou une ? » à deux réponses, deux tiers d'images à trouver parmi trois.
  // Avec seulement deux réponses à chaque fois, on réussirait trop souvent en touchant au hasard (verifier.js donne les chances).
  function moitie(m, a, b) {
    m.base = function () { return a().concat(b()); };
    m.tirage = function (rng, n) {
      var na = n === 1 ? (rng() < 0.34 ? 1 : 0) : Math.floor(n / 3);
      return melange(equilibre(a(), na, rng).concat(equilibre(b(), n - na, rng)), rng);
    };
    return m;
  }
  function spectacle(age, liste, retenir) {
    var m = { age: age, id: 'spectacle', titre: 'Le grand spectacle', sous: 'Tout mélangé !', icone: 'chapiteau', retenir: retenir, base: function () { var b = []; liste.forEach(function (x) { b = b.concat(x.base()); }); return b; } };
    m.tirage = function (rng, n) {
      var ordre = melange(liste, rng), out = [], i;
      for (i = 0; i < n; i++) out.push(ordre[i % ordre.length].tirage(rng, 1)[0]);
      return melange(out, rng);
    };
    return m;
  }
  // Du plus simple au plus difficile. La progression est gardée par identifiant : changer l'ordre ne perd rien.
  var M4 = [
    mission(4, 'familles', 'Les familles', '', 'malle', B4.familles, 'Les mots se rangent en familles : les animaux, les fruits, les habits.'),
    moitie(mission(4, 'un-une', 'Un ou une ?', '', 'lune', null, 'On dit « un » ou « une » devant un mot : un chat, une lune.'), B4.unune, B4.quelun),
    mission(4, 'plusieurs', 'Un ou plusieurs ?', '', 'cerise', B4.plusieurs, '« Un » ou « une », c’est un seul. « Des », c’est plusieurs : un chat, des chats.'),
    moitie(mission(4, 'le-la', 'Le ou la ?', '', 'ballon', null, '« Le » va avec « un », « la » va avec « une » : un chat, le chat ; une lune, la lune.'), B4.lela, B4.quelle),
    mission(4, 'contraires', 'Les contraires', '', 'c-jour', B4.contraires, 'Deux contraires disent l’inverse l’un de l’autre : grand et petit, jour et nuit.'),
    mission(4, 'le-la-les', 'Le, la ou les ?', '', 'étoile', B4.lelales, 'Un seul : « le » ou « la ». Plusieurs : « les ».'),
    mission(4, 'intrus', 'L’intrus', '', 'poisson', B4.intrus, 'L’intrus, c’est celui qui n’est pas de la même famille que les autres.'),
    mission(4, 'rimes', 'Les rimes', '', 'chat', B4.rimes, 'Deux mots riment quand ils finissent par le même son : chapeau, bateau.')
  ];
  M4.push(spectacle(4, M4.slice(), 'Tu connais les petits mots un, une, le, la, les, les familles, les contraires et les rimes.'));
  var M7 = [
    mission(7, 'ponctuation', 'La ponctuation', 'Point, virgule, majuscule', '. ? !', B7.ponctuation, 'Une phrase commence par une majuscule. Elle se termine par un point, un point d’interrogation ou un point d’exclamation.'),
    mission(7, 'temps', 'Passé, présent, futur', 'Hier, aujourd’hui, demain', 'c-jour', B7.temps, 'Hier, c’est le passé. Maintenant, c’est le présent. Demain, c’est le futur. Le verbe change avec le temps.'),
    mission(7, 'verbe', 'Le verbe', 'Le trouver dans la phrase', 'V', B7.verbe, 'Le verbe dit ce que fait le sujet, ou ce qu’il est. C’est le mot qui change avec le temps : il saute, il sautait, il sautera.'),
    mission(7, 'sujet', 'Le sujet', 'Qui est-ce qui… ?', 'S', B7.sujet, 'Pour trouver le sujet, on pose la question « Qui est-ce qui… ? » devant le verbe.'),
    mission(7, 'natures', 'La nature des mots', 'Nom, verbe, adjectif, déterminant', 'abc', B7.natures, 'Le nom désigne une personne, un animal ou une chose. Le déterminant l’accompagne, l’adjectif dit comment il est. Le verbe dit ce que l’on fait.'),
    mission(7, 'feminin', 'Masculin, féminin', 'Un lion, une lionne', '-e', B7.feminin, 'Au féminin, on ajoute souvent un e : un ami, une amie. Parfois la fin du mot change : un danseur, une danseuse.'),
    mission(7, 'pluriel', 'Singulier, pluriel', 'Un cheval, des chevaux', '-s -x', B7.pluriel, 'Au pluriel, on ajoute le plus souvent un s. Les noms en -eau prennent un x, les noms en -al font souvent -aux.'),
    mission(7, 'accords', 'Les accords', 'Le nom et son adjectif', '=', B7.accords, 'L’adjectif s’accorde avec son nom. Le plus souvent, on ajoute un e au féminin et un s au pluriel.'),
    mission(7, 'present', 'Le présent', 'Les verbes en -er', '-er', B7.present, 'Au présent, les verbes en -er se terminent par -e, -es, -e, -ons, -ez, -ent. Seule exception : le verbe aller.'),
    mission(7, 'etre-avoir', 'Être et avoir', 'Au présent', 'ê·a', B7.etreavoir, 'Être : je suis, tu es, il est, nous sommes, vous êtes, ils sont. Avoir : j’ai, tu as, il a, nous avons, vous avez, ils ont.')
  ];
  M7.push(spectacle(7, M7.slice(), 'Tu sais reconnaître les mots, les accorder et conjuguer au présent.'));

  var Q = {};       // les exercices des tout-petits (petits.js) et des plus grands (grands.js)
  function question(it, rng) {
    var q = (Q4[it.k] || Q7[it.k] || Q[it.k])(it, rng || Math.random);
    q.item = it; q.forme = q.forme || 'choix';
    return q;
  }

  // Une étape se gagne par des réussites du premier coup : à 4 ans, 5 étoiles en 6 questions au plus (on s'arrête dès la cinquième) ;
  // à 7 ans, 8 questions, il en faut 6. Répondre au hasard ne suffit pas (verifier.js donne les chances).
  var REGLES = { 4: { objectif: 5, total: 6, lot: 6, court: true }, 7: { objectif: 6, total: 8, lot: 8 } };

  var api = {
    MISSIONS: { 4: M4, 7: M7 }, REGLES: REGLES, question: question, melange: melange, Q: Q,
    outils: { maj: maj, g: g, voyelle: voyelle, un: un, le: le, plurielNom: plurielNom, mission: mission, spectacle: spectacle },
    NOMS: NOMS, CONTRAIRES: CONTRAIRES, PHRASES: PHRASES, LUES: LUES, SUJETS: SUJETS, SUJETS_EA: SUJETS_EA, VERBES_ER: VERBES_ER, PLURIELS: PLURIELS, ACCORDS_SV: ACCORDS_SV, FEMININS: FEMININS, GN: GN, TEMPS: TEMPS,
    FINS_DE_PHRASE: FINS_DE_PHRASE, LISTES: LISTES, BIEN_ECRITES: BIEN_ECRITES, IMG_NOM: IMG_NOM, IMG_SUITE: IMG_SUITE, IMG_PHRASE: IMG_PHRASE
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Cirque = api;
})(typeof window !== 'undefined' ? window : this);
