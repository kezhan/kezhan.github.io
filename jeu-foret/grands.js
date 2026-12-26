/* Les détectives de la forêt : les enquêtes difficiles (série 9). Huit enquêtes, quatre outils de naturaliste :
 *   cle     : une clé de détermination, des questions oui ou non jusqu'au nom ;
 *   reseau  : un réseau alimentaire, où une flèche veut dire « est mangé par » ;
 *   cernes  : une carotte de bois, un cerne par année ;
 *   mesure  : des traces, une règle, la neige et un peu de calcul.
 * fabriquer(q, alea) tire une partie au sort : une liste d'étapes { v dessin, q question, r 'choix' | 'noeuds', choix, bon, aide, dit, ok }.
 * Tout est calculé d'après les données ci-dessous ; outils/verifier.js recalcule chaque réponse à sa façon. */
(function () {
  'use strict';
  var COUPE = 2025;

  /* ---------- la clé des arbres : elle sert pour ces neuf arbres-là, pas pour tous ---------- */
  var ARBRES = {
    question: { aiguilles: 'A-t-il des aiguilles ?', deux: 'Les aiguilles sont-elles attachées par deux ?', folioles: 'La feuille est-elle faite de plusieurs petites feuilles sur une même tige ?', main: 'Les petites feuilles partent-elles toutes du même point ?',
      lobes: 'Le bord a-t-il de grands creux ?', pointes: 'Les grandes avancées finissent-elles en pointe ?', dents: 'Le bord a-t-il des dents ?', longue: 'La feuille est-elle longue, au moins deux fois plus longue que large ?' },
    aide: { aiguilles: 'Une aiguille est fine et dure. Une feuille est plate et large.', deux: 'Regarde le bas des aiguilles : combien sortent du même endroit ?', folioles: 'Ces petites feuilles s’appellent des folioles. Cherche une tige qui en porte plusieurs.', main: 'Suis chaque petite feuille jusqu’à la tige : les points d’attache sont-ils au même endroit ?',
      lobes: 'Suis le bord avec ton doigt : rentre-t-il loin vers le milieu ?', pointes: 'Regarde le bout de chaque avancée : pointu ou arrondi ?', dents: 'Regarde le bord de près : est-il lisse, ou comme une scie ?', longue: 'Compare la longueur et la largeur de la feuille.' },
    suite: { aiguilles: ['deux', 'folioles'], deux: ['=pin', '=epicea'], folioles: ['main', 'lobes'], main: ['=marronnier', '=frene'], lobes: ['pointes', 'dents'], pointes: ['=erable', '=chene'], dents: ['longue', '=hetre'], longue: ['=chataignier', '=bouleau'] },
    debut: 'aiguilles',
    fiches: {
      pin: { nom: 'Pin sylvestre', le: 'le pin sylvestre', note: 'Ses aiguilles vont par deux.', dit: { aiguilles: 'Oui : elles sont fines et dures.', deux: 'Oui : deux aiguilles sortent toujours du même point.' } },
      epicea: { nom: 'Épicéa', le: 'l’épicéa', note: 'Ses aiguilles sont attachées une par une, tout autour du rameau.', dit: { aiguilles: 'Oui : elles sont fines et dures.', deux: 'Non : chaque aiguille est seule.' } },
      marronnier: { nom: 'Marronnier', le: 'le marronnier', note: 'Sa feuille ressemble à une main ouverte.', dit: { aiguilles: 'Non : elle est plate et large.', folioles: 'Oui : c’est une seule feuille, faite de sept folioles.', main: 'Oui : elles partent du même point, comme les doigts d’une main.' } },
      frene: { nom: 'Frêne', le: 'le frêne', note: 'Ses folioles sont face à face, le long de la tige.', dit: { aiguilles: 'Non : elle est plate.', folioles: 'Oui : c’est une seule feuille, faite de neuf folioles.', main: 'Non : elles sont rangées le long de la tige.' } },
      erable: { nom: 'Érable plane', le: 'l’érable plane', note: 'Ses avancées, les lobes, finissent en pointe.', dit: { aiguilles: 'Non : elle est plate et large.', folioles: 'Non : elle est d’un seul morceau.', lobes: 'Oui : le bord rentre loin entre les avancées, qu’on appelle des lobes.', pointes: 'Oui : les lobes finissent en pointe.' } },
      chene: { nom: 'Chêne', le: 'le chêne', note: 'Ses lobes sont arrondis.', dit: { aiguilles: 'Non : elle est plate et large.', folioles: 'Non : elle est d’un seul morceau.', lobes: 'Oui : le bord rentre entre les avancées, qu’on appelle des lobes.', pointes: 'Non : les lobes sont arrondis.' } },
      chataignier: { nom: 'Châtaignier', le: 'le châtaignier', note: 'Sa feuille est très longue, avec des dents bien pointues.', dit: { aiguilles: 'Non : elle est plate.', folioles: 'Non : elle est d’un seul morceau.', lobes: 'Non : il n’y a que de petites dents, pas de grands creux.', dents: 'Oui : le bord est comme une scie.', longue: 'Oui : elle est bien plus longue que large.' } },
      bouleau: { nom: 'Bouleau', le: 'le bouleau', note: 'Sa petite feuille est presque un triangle, avec des dents.', dit: { aiguilles: 'Non : elle est plate.', folioles: 'Non : elle est d’un seul morceau.', lobes: 'Non : il n’y a que de petites dents, pas de grands creux.', dents: 'Oui : le bord est comme une scie.', longue: 'Non : elle est presque aussi large que longue.' } },
      hetre: { nom: 'Hêtre', le: 'le hêtre', note: 'Son bord est lisse, à peine ondulé.', dit: { aiguilles: 'Non : elle est plate et large.', folioles: 'Non : elle est d’un seul morceau.', lobes: 'Non : le bord ne rentre pas.', dents: 'Non : le bord est lisse, à peine ondulé.' } }
    }
  };

  /* ---------- la clé des animaux : dans quel groupe les ranger ---------- */
  var BETES = {
    question: { poils: 'A-t-il des poils ?', ailes: 'Peut-il voler ?', plumes: 'A-t-il des plumes ?', yeux: 'Ses deux yeux regardent-ils devant, comme les nôtres ?', os: 'A-t-il un squelette, avec des os ?', pattes: 'A-t-il des pattes ?' },
    aide: { poils: 'Pense à son ventre et à sa tête : fourrure, plumes, ou peau nue ?', ailes: 'Pense à la façon dont il se déplace.', plumes: 'Seuls les oiseaux ont des plumes.', yeux: 'Regarde sa tête : les yeux sont-ils devant, ou sur les côtés ?', os: 'Un ver ou une chenille est tout mou : il n’y a pas d’os dedans.', pattes: 'Regarde bien sous son corps.' },
    suite: { poils: ['ailes', 'plumes'], ailes: ['=chauvesouris', '=herisson'], plumes: ['yeux', 'os'], yeux: ['=chouette', '=pic'], os: ['=grenouille', 'pattes'], pattes: ['=chenille', '=ver'] },
    debut: 'poils',
    fiches: {
      chauvesouris: { nom: 'Mammifère qui vole', le: 'la chauve-souris', note: 'La chauve-souris n’est pas un oiseau : c’est un mammifère. Elle allaite son petit.', dit: { poils: 'Oui : son corps est couvert de fourrure.', ailes: 'Oui : ses ailes sont faites de peau, tendue entre ses doigts.' } },
      herisson: { nom: 'Mammifère', le: 'le hérisson', note: 'Le hérisson est un mammifère. Ses piquants sont des poils devenus très durs.', dit: { poils: 'Oui : son ventre est poilu, et ses piquants sont des poils très durs.', ailes: 'Non : il marche.' } },
      chouette: { nom: 'Oiseau rapace', le: 'la chouette', note: 'La chouette est un oiseau. Avec ses deux yeux devant, elle juge bien les distances.', dit: { poils: 'Non : ce sont des plumes.', plumes: 'Oui : et des plumes très douces, qui volent sans bruit.', yeux: 'Oui : ses grands yeux sont tous les deux devant.' } },
      pic: { nom: 'Oiseau grimpeur', le: 'le pic', note: 'Le pic est un oiseau. Il s’appuie sur sa queue pour grimper.', dit: { poils: 'Non : ce sont des plumes.', plumes: 'Oui : des plumes noires, blanches et rouges.', yeux: 'Non : il a un œil de chaque côté de la tête.' } },
      grenouille: { nom: 'Amphibien', le: 'la grenouille', note: 'La grenouille est un amphibien : petite, elle vit dans l’eau ; grande, elle va aussi sur la terre.', dit: { poils: 'Non : sa peau est nue et humide.', plumes: 'Non : sa peau est nue.', os: 'Oui : elle a un squelette, comme nous.' } },
      chenille: { nom: 'Insecte', le: 'la chenille', note: 'La chenille est un jeune insecte : elle deviendra un papillon.', dit: { poils: 'Non : celle-ci a la peau nue. Même chez une chenille velue, ce ne sont pas de vrais poils de mammifère.', plumes: 'Non : sa peau est nue.', os: 'Non : son corps est tout mou.', pattes: 'Oui : elle marche sur de petites pattes.' } },
      ver: { nom: 'Annélide', le: 'le ver de terre', note: 'Le ver de terre est un annélide : son corps est fait d’anneaux.', dit: { poils: 'Non : sa peau est nue et humide.', plumes: 'Non : sa peau est nue.', os: 'Non : son corps est tout mou.', pattes: 'Non : il avance en étirant son corps.' } }
    }
  };

  /* ---------- les réseaux : [qui est mangé, par qui] ; places en centièmes du cadre ---------- */
  var RESEAUX = {
    printemps: { places: { feuilleChene: [16, 88], gland: [50, 88], herbe: [84, 88], chenille: [16, 60], mulot: [50, 60], lapin: [84, 60], mesange: [16, 32], chouette: [34, 10], renard: [70, 12] },
      fleches: [['feuilleChene', 'chenille'], ['gland', 'mulot'], ['herbe', 'lapin'], ['chenille', 'mesange'], ['mesange', 'chouette'], ['mulot', 'chouette'], ['mulot', 'renard'], ['lapin', 'renard']] },
    automne: { places: { feuilleChene: [28, 88], gland: [73, 88], ver: [28, 61], mulot: [78, 61], herisson: [11, 35], sanglier: [51, 36], blaireau: [26, 10], renard: [64, 10], chouette: [89, 27] },
      fleches: [['feuilleChene', 'ver'], ['gland', 'mulot'], ['gland', 'sanglier'], ['ver', 'sanglier'], ['ver', 'herisson'], ['ver', 'blaireau'], ['herisson', 'blaireau'], ['mulot', 'renard'], ['mulot', 'chouette']] }
  };
  var NOMS = { feuilleChene: 'la feuille de chêne', gland: 'le gland', herbe: 'l’herbe', chenille: 'la chenille', mulot: 'le mulot', lapin: 'le lapin', mesange: 'la mésange', chouette: 'la chouette', renard: 'le renard', ver: 'le ver de terre', herisson: 'le hérisson', sanglier: 'le sanglier', blaireau: 'le blaireau' };
  var PLUR = { chenille: 'les chenilles', mulot: 'les mulots', lapin: 'les lapins', ver: 'les vers de terre' };
  var PLANTES = ['feuilleChene', 'gland', 'herbe'];
  function mangeursDe(R, x) { return R.fleches.filter(function (f) { return f[0] === x; }).map(function (f) { return f[1]; }); }
  function repasDe(R, x) { return R.fleches.filter(function (f) { return f[1] === x; }).map(function (f) { return f[0]; }); }
  function chaines(R, x) { var l = repasDe(R, x); return l.length ? [].concat.apply([], l.map(function (y) { return chaines(R, y).map(function (c) { return c.concat(x); }); })) : [[x]]; }
  function liste(l) { l = l.map(function (x) { return NOMS[x]; }); return l.length > 1 ? l.slice(0, -1).join(', ') + ' et ' + l[l.length - 1] : l[0]; }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function virgule(x) { return String(Math.round(x * 100) / 100).replace('.', ','); }

  var TAILLES = { chevreuil: { de: 4, a: 5, texte: 'Chevreuil : 4 à 5 cm' }, sanglier: { de: 5, a: 7, texte: 'Sanglier : 5 à 7 cm, et deux gardes derrière' }, cerf: { de: 7, a: 9, texte: 'Cerf : 7 à 9 cm' } };

  var ENQUETES = [
    { id: 'cle-arbres', saison: 'printemps', animal: 'ecureuil', titre: 'La clé des arbres', genre: 'cle', bravo: 'Bravo ! Avec une clé de détermination, des questions simples mènent jusqu’au nom. L’écureuil, lui, connaît tous ces arbres par leurs graines.' },
    { id: 'reseau-printemps', saison: 'printemps', animal: 'mesange', titre: 'Le réseau du chêne', genre: 'reseau', bravo: 'Bravo ! Les chaînes alimentaires se croisent : elles forment un réseau. Si un maillon manque, d’autres le sentent.' },
    { id: 'cernes-ete', saison: 'ete', animal: 'pic', titre: 'L’âge d’un arbre', genre: 'cernes', bravo: 'Bravo ! Chaque année, l’arbre ajoute un cerne sous son écorce. Le pic, lui, cherche des insectes sous l’écorce et dans le bois.' },
    { id: 'mesure-ete', saison: 'ete', animal: 'cerf', titre: 'Mesurer une trace', genre: 'mesure', bravo: 'Bravo ! Une trace bien mesurée évite de confondre le chevreuil, le sanglier et le cerf.' },
    { id: 'reseau-automne', saison: 'automne', animal: 'blaireau', titre: 'Le réseau du sol', genre: 'reseau', bravo: 'Bravo ! Les vers de terre nourrissent beaucoup d’animaux, et ils mangent les feuilles mortes : le sol leur doit beaucoup.' },
    { id: 'cle-animaux', saison: 'automne', animal: 'chauvesouris', titre: 'Ranger les animaux', genre: 'cle', bravo: 'Bravo ! Pour ranger les animaux, on regarde ce qu’ils ont, pas ce qu’ils font : la chauve-souris vole, mais elle a des poils.' },
    { id: 'cernes-hiver', saison: 'hiver', animal: 'chouette', titre: 'Le bois raconte', genre: 'cernes', bravo: 'Bravo ! Sécheresses, incendies : le bois garde la mémoire des années. La chouette niche souvent dans un vieil arbre creux.' },
    { id: 'mesure-hiver', saison: 'hiver', animal: 'renard', titre: 'La nuit dans la neige', genre: 'mesure', bravo: 'Bravo ! Une trace dit qui est passé, et parfois quand. Le renard trotte souvent presque en ligne droite.' }
  ];

  function fabriquer(q, alea) {
    alea = alea || Math.random;
    var tire = function (l) { return l[Math.floor(alea() * l.length)]; };
    var entre = function (a, b) { return a + Math.floor(alea() * (b - a + 1)); };
    var mele = function (l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; };
    // des nombres à choisir : le bon, puis les pièges, sans doublon ni nombre impossible, du plus petit au plus grand
    var nombres = function (bon, pieges, unite) { var l = [bon]; pieges.forEach(function (x) { if (l.length < 4 && x > 0 && l.indexOf(x) < 0) l.push(x); }); l.sort(function (a, b) { return a - b; }); return l.map(function (x) { return virgule(x) + (unite ? '\u00a0' + unite : ''); }); };
    var E = [];

    if (q.genre === 'cle') {
      var K = q.id === 'cle-arbres' ? ARBRES : BETES, ids = Object.keys(K.fiches), pris;
      if (K === ARBRES) pris = [tire(['pin', 'epicea', 'marronnier', 'frene']), tire(['erable', 'chene']), tire(['chataignier', 'bouleau', 'hetre'])];
      else pris = ['chauvesouris', tire(['chouette', 'pic', 'herisson']), tire(['grenouille', 'chenille', 'ver'])];
      mele(pris).forEach(function (x, k) {
        var n = K.debut, f = K.fiches[x], chemin = [];
        while (n[0] !== '=') {
          var ici = n, oui = /^Oui/.test(f.dit[n]), suite = K.suite[n][oui ? 0 : 1], fin = suite[0] === '=';
          E.push({ v: { cle: K === ARBRES ? 'feuille' : 'animal', x: x, chemin: chemin.slice() }, sur: (K === ARBRES ? 'Arbre ' : 'Animal ') + (k + 1) + ' sur 3', q: K.question[ici], r: 'choix', choix: ['Oui', 'Non'], bon: oui ? 'Oui' : 'Non', aide: K.aide[ici], dit: f.dit[ici], ok: fin ? (K === ARBRES ? 'C’est ' + f.le + ' ! ' : f.nom + '. ') + f.note : '', vite: !fin });
          chemin.push([K.question[ici], oui ? 'Oui' : 'Non']); n = suite;
        }
      });
      return E;
    }

    if (q.genre === 'reseau') {
      var nom = q.id === 'reseau-printemps' ? 'printemps' : 'automne', R = RESEAUX[nom], v = { reseau: nom }, tous = Object.keys(R.places);
      var noeuds = function (texte, bon, aide, ok) { E.push({ v: v, q: texte, r: 'noeuds', bon: bon, aide: aide, dit: 'Il fallait toucher : ' + liste(bon) + '.', ok: ok }); };
      var retire = function (x, texte, bon, ok) { E.push({ v: { reseau: nom, sans: x }, q: texte, r: 'noeuds', bon: bon, aide: 'Pars ' + (x === 'chenille' ? 'de la chenille' : 'du ' + NOMS[x].slice(3)) + ' et suis ses flèches. Elles mènent à ceux qui ' + (x === 'chenille' ? 'la' : 'le') + ' mangent.', dit: 'Il fallait toucher : ' + liste(bon) + '.', ok: ok }); };
      if (nom === 'printemps') {
        var a = tire(['renard', 'chouette']);
        noeuds('La flèche veut dire « est mangé par ». Touche tout ce que mange ' + NOMS[a] + '.', repasDe(R, a), 'Cherche les flèches qui arrivent sur ' + NOMS[a] + ', et remonte-les.', maj(NOMS[a]) + ' mange ici deux animaux : ' + liste(repasDe(R, a)) + '.');
        noeuds('Touche tous les producteurs : ceux qui ne mangent personne.', PLANTES.filter(function (x) { return R.places[x]; }), 'Un producteur fabrique sa nourriture avec la lumière. Aucune flèche n’arrive sur lui.', 'Ce sont les plantes. Avec la lumière, l’air et l’eau, elles fabriquent leur nourriture.');
        var y = tire(['mulot', 'lapin', 'chenille']);
        retire(y, 'Imagine : ' + PLUR[y] + ' ont disparu. Qui perd au moins une partie de ses repas ?', mangeursDe(R, y), y === 'chenille' ? 'La mésange n’a plus rien à manger ici. Et si elle part, la chouette aura moins à manger aussi !' : 'Il reste d’autres proies, mais il faudra en trouver davantage.');
        var c = tire(['renard', 'chouette']), lg = chaines(R, 'chouette').map(function (l) { return l.length; });
        if (alea() < 0.5) E.push({ v: v, q: 'Combien de chaînes partent d’une plante et arrivent ' + (c === 'renard' ? 'au renard' : 'à la chouette') + ' ?', r: 'choix', choix: ['1', '2', '3', '4'], bon: String(chaines(R, c).length), aide: 'Pars ' + (c === 'renard' ? 'du renard' : 'de la chouette') + ' et remonte chaque flèche, jusqu’à une plante.', dit: chaines(R, c).map(function (l) { return liste2(l); }).join(' Et : ') , ok: chaines(R, c).map(function (l) { return liste2(l); }).join(' Et : ') });
        else E.push({ v: v, q: 'La chaîne la plus longue compte combien d’êtres vivants, avec la plante ?', r: 'choix', choix: ['2', '3', '4', '5'], bon: String(Math.max.apply(null, lg)), aide: 'Pars d’une plante et suis les flèches jusqu’en haut. Compte les images, pas les flèches.', dit: 'C’est la chaîne de la feuille de chêne : feuille, chenille, mésange, chouette.', ok: 'La feuille, la chenille, la mésange, puis la chouette : quatre êtres vivants, et trois flèches.' });
      } else {
        noeuds('La flèche veut dire « est mangé par ». Touche tous ceux qui mangent des vers de terre.', mangeursDe(R, 'ver'), 'Pars du ver de terre et suis ses trois flèches.', 'Le sanglier, le hérisson et le blaireau : le ver de terre nourrit beaucoup de monde.');
        noeuds('Un omnivore mange des plantes et des animaux. Touche l’omnivore de ce réseau.', tous.filter(function (x) { var l = repasDe(R, x); return l.some(function (z) { return PLANTES.indexOf(z) >= 0; }) && l.some(function (z) { return PLANTES.indexOf(z) < 0; }); }), 'Cherche celui qui reçoit deux flèches : une d’une plante, une d’un animal.', 'Le sanglier fouille le sol : il y trouve des glands et des vers. En vrai, le blaireau est omnivore lui aussi.');
        var w = tire(['ver', 'mulot']);
        retire(w, 'Imagine : ' + PLUR[w] + ' ont disparu. Qui n’a plus rien à manger, dans ce réseau ?', mangeursDe(R, w).filter(function (x) { return repasDe(R, x).length === 1; }), w === 'ver' ? 'Le hérisson n’a plus rien. Le sanglier garde les glands, et le blaireau peut encore manger un hérisson.' : 'Ici, le renard et la chouette ne mangent que des mulots. En vrai, ils ont d’autres proies.');
        var d = tire(['blaireau', 'sanglier', 'renard']);
        E.push({ v: v, q: 'Combien de chaînes partent d’une plante et arrivent au ' + d + ' ?', r: 'choix', choix: ['1', '2', '3', '4'], bon: String(chaines(R, d).length), aide: 'Pars du ' + d + ' et remonte chaque flèche, jusqu’à une plante.', dit: chaines(R, d).map(liste2).join(' Et : '), ok: chaines(R, d).map(liste2).join(' Et : ') });
      }
      return E;
    }

    if (q.genre === 'cernes') {
      // larg : de l'écorce vers le cœur ; larg[0] est le cerne de l'année de la coupe
      var n = entre(9, 13), larg = [], k, secs = [], ete = q.id === 'cernes-ete';
      for (k = 0; k < n; k++) larg.push(entre(9, 12) / 10);
      var nbSecs = ete ? 1 : entre(2, 3), possibles = []; for (k = 1; k <= n - 3; k++) possibles.push(k);
      do { secs = mele(possibles).slice(0, nbSecs); } while (secs.some(function (x) { return secs.some(function (y) { return x !== y && Math.abs(x - y) < 2; }); }));     // on retire tout le tirage : une place gardée à tort pourrait bloquer la suivante
      secs.forEach(function (z) { larg[z] = 0.42; });
      var bois = function (plus) { var o = { larg: larg }; Object.keys(plus || {}).forEach(function (z) { o[z] = plus[z]; }); return { cernes: o }; };
      E.push({ v: bois(), q: 'Cet arbre a été coupé fin ' + COUPE + '. Combien d’années a-t-il vécu ?', r: 'choix', choix: nombres(n, [n * 2, n - 1, n + 1], 'ans'), bon: n + '\u00a0ans', aide: 'Un cerne, c’est une bande claire et une bande foncée. Compte seulement les bandes foncées.', dit: 'Il y a ' + n + ' bandes foncées : ' + n + ' années.', ok: 'Au printemps, le bois pousse vite : il est clair. En été, il pousse lentement : il est foncé. Une bande de chaque, c’est un an.' });
      if (ete) {
        var i = entre(2, 5); while (i === secs[0]) i = entre(2, 5);
        E.push({ v: bois({ marques: [['A', i]] }), q: 'Le cerne juste sous l’écorce est celui de ' + COUPE + '. En quelle année a poussé le cerne A ?', r: 'choix', choix: [COUPE - i - 1, COUPE - i, COUPE - i + 1, COUPE + i].map(String), bon: String(COUPE - i), aide: 'Pars de l’écorce : ' + COUPE + ', puis ' + (COUPE - 1) + '… et compte à rebours jusqu’à A.', dit: 'De l’écorce à A, on recule de ' + i + ' années : ' + COUPE + ' − ' + i + ' = ' + (COUPE - i) + '.', ok: COUPE + ' − ' + i + ' = ' + (COUPE - i) + '. Plus on va vers le cœur, plus on remonte le temps.' });
        var autres = []; for (k = 1; k < n - 1; k++) if (Math.abs(k - secs[0]) > 1) autres.push(k); autres = mele(autres); var deux = [autres[0], autres.filter(function (z) { return Math.abs(z - autres[0]) > 1; })[0]];
        var trois = deux.concat(secs[0]).sort(function (x, y) { return x - y; }), lettres = ['A', 'B', 'C'], m = trois.map(function (z, j) { return [lettres[j], z]; }), lettreSec = lettres[trois.indexOf(secs[0])];
        E.push({ v: bois({ marques: m }), q: 'Quand l’eau manque, l’arbre grandit peu. Quel cerne montre une année très sèche ?', r: 'choix', choix: lettres, bon: lettreSec, aide: 'Compare la largeur des trois cernes : lequel est le plus mince ?', dit: 'Le cerne ' + lettreSec + ' est bien plus mince que les autres.', ok: 'Ce cerne est très mince : cette année-là, l’arbre a peu grandi.' });
        var p = trois[1], ag = n - p;
        E.push({ v: bois({ marques: m }), q: 'Quel âge avait l’arbre à la fin de l’année du cerne B ?', r: 'choix', choix: nombres(ag, [p + 1, ag + 1, ag - 1, ag + 2], ''), bon: String(ag), aide: 'Cette fois, compte depuis le cœur : c’est là que l’arbre est né.', dit: 'Du cœur jusqu’à B, il y a ' + ag + ' cernes.', ok: 'Depuis le cœur, B est le cerne numéro ' + ag + ' : l’arbre finissait sa ' + (ag === 1 ? '1re' : ag + 'e') + ' année.' });
      } else {
        E.push({ v: bois(), q: 'Un cerne très mince montre une année sèche. Combien d’années très sèches cet arbre a-t-il connues ?', r: 'choix', choix: ['1', '2', '3', '4'], bon: String(nbSecs), aide: 'Cherche les bandes foncées très serrées : là, l’arbre a peu grandi.', dit: 'Il y a ' + nbSecs + ' cernes très minces.', ok: nbSecs + ' cernes sont bien plus minces que les autres.' });
        var feu = entre(3, 6); while (secs.indexOf(feu) >= 0) feu = entre(3, 6);
        E.push({ v: bois({ feu: feu }), q: 'La marque noire est la trace d’un incendie. En quelle année a-t-il eu lieu ?', r: 'choix', choix: [COUPE - feu - 1, COUPE - feu, COUPE - feu + 1, COUPE + feu].map(String), bon: String(COUPE - feu), aide: 'Le cerne sous l’écorce est celui de ' + COUPE + '. Compte à rebours jusqu’à la marque noire.', dit: COUPE + ' − ' + feu + ' = ' + (COUPE - feu) + '.', ok: 'La marque est dans le cerne de ' + (COUPE - feu) + ', ' + feu + ' années avant la coupe.' });
        var g = entre(1, 3), h = g + entre(3, 5);
        E.push({ v: bois({ marques: [['A', g], ['B', h]] }), q: 'Combien d’années séparent le cerne B du cerne A ?', r: 'choix', choix: nombres(h - g, [h - g + 1, h - g - 1, h + g], ''), bon: String(h - g), aide: 'Pars de B, puis avance d’un cerne à la fois jusqu’à A. Compte tes pas, pas le cerne de départ.', dit: 'De B à A, on fait ' + (h - g) + ' pas.', ok: 'B a poussé en ' + (COUPE - h) + ' et A en ' + (COUPE - g) + ' : ' + (h - g) + ' années d’écart.' });
        var nb = tire([20, 30, 40, 50]), mm = tire([2, 3, 4]), dia = nb * mm * 2 / 10;
        E.push({ v: bois(), q: 'Un gros arbre a ' + nb + '\u00a0cernes de ' + mm + '\u00a0mm chacun. Quel est le diamètre de son tronc, sans l’écorce ?', r: 'choix', choix: nombres(dia, [dia / 2, dia * 10, dia * 2], 'cm'), bon: virgule(dia) + '\u00a0cm', aide: 'Du cœur à l’écorce, c’est le rayon : ' + nb + ' × ' + mm + '\u00a0mm. Le diamètre traverse tout le tronc : deux rayons.', dit: 'Rayon : ' + nb + ' × ' + mm + ' = ' + nb * mm + '\u00a0mm, donc ' + virgule(nb * mm / 10) + '\u00a0cm. Diamètre : le double.', ok: virgule(nb * mm / 10) + '\u00a0cm de chaque côté du cœur : ' + virgule(dia) + '\u00a0cm en tout.' });
      }
      return E;
    }

    /* mesure */
    if (q.id === 'mesure-ete') {
      var LONG = { chevreuil: [4, 4.5], sanglier: [5.5, 6, 6.5], cerf: [7.5, 8, 8.5] }, prises = mele(['chevreuil', 'sanglier', 'cerf']).slice(0, 2); if (prises.indexOf('cerf') < 0) prises[1] = 'cerf';
      prises.forEach(function (x, j) {
        var l = tire(LONG[x]), de = entre(1, 3), a2 = de + l;
        E.push({ v: { regle: { animal: x, de: de, long: l } }, q: (j ? 'Voici une autre trace.' : 'Voici une trace de sabots dans la boue.') + ' Quelle est sa longueur, sans les gardes ?', r: 'choix', choix: nombres(l, [a2, l + 1, l - 1, l + 2], 'cm'), bon: virgule(l) + '\u00a0cm', aide: 'Attention : la trace ne commence pas à zéro. Elle va de ' + de + ' à ' + virgule(a2) + '.', dit: virgule(a2) + ' − ' + de + ' = ' + virgule(l) + '\u00a0cm.', ok: virgule(a2) + ' − ' + de + ' = ' + virgule(l) + '\u00a0cm. On compte les centimètres entre le début et la fin.' });
        E.push({ v: { regle: { animal: x, de: de, long: l } }, q: 'La trace mesure ' + virgule(l) + '\u00a0cm. Voici ton carnet : qui est passé ?', r: 'choix', choix: Object.keys(TAILLES).map(function (z) { return TAILLES[z].texte; }), long: true, bon: TAILLES[x].texte, aide: 'Cherche dans le carnet entre quels nombres se trouve ' + virgule(l) + '. Regarde aussi s’il y a deux petites marques derrière.', dit: virgule(l) + ' se trouve entre ' + TAILLES[x].de + ' et ' + TAILLES[x].a + '.', ok: virgule(l) + ' est entre ' + TAILLES[x].de + ' et ' + TAILLES[x].a + ' : c’est ' + NOMS2[x] + ' !' });
      });
      var pas = tire([55, 60, 65, 70]), nbp = tire([10, 20, 30]), dist = pas * nbp / 100;
      E.push({ v: { pas: { animal: 'cerf', cm: pas } }, q: 'Un pas du cerf mesure ' + pas + '\u00a0cm. Quelle distance fait-il en ' + nbp + ' pas ?', r: 'choix', choix: nombres(dist, [dist * 10, dist / 10, dist + 10], 'm'), bon: virgule(dist) + '\u00a0m', aide: 'Calcule en centimètres, puis pense que 100\u00a0cm font 1\u00a0m.', dit: nbp + ' × ' + pas + ' = ' + nbp * pas + '\u00a0cm, et 100\u00a0cm font 1\u00a0m.', ok: nbp + ' × ' + pas + '\u00a0cm = ' + nbp * pas + '\u00a0cm, donc ' + virgule(dist) + '\u00a0m.' });
      return E;
    }
    var dessus = tire(['renard', 'lapin']), dessous = dessus === 'renard' ? 'lapin' : 'renard';
    E.push({ v: { croise: [dessous, dessus] }, q: 'Deux pistes se croisent. Qui est passé en dernier ?', r: 'choix', choix: ['Le lapin', 'Le renard', 'On ne peut pas savoir'], long: true, bon: maj(NOMS[dessus]), aide: 'Regarde où les traces se touchent : laquelle est entière, laquelle est abîmée ?', dit: 'La trace ' + (dessus === 'renard' ? 'du renard' : 'du lapin') + ' est entière : elle est par-dessus.', ok: 'Sa trace est entière et recouvre l’autre : ' + NOMS[dessus] + ' est passé après ' + NOMS[dessous] + '.' });
    var etats = mele([['nettes', 'bien nettes, sans neige dedans', 'Après minuit', 'La neige ne tombait plus : rien n’a rempli les traces.'], ['moitie', 'à moitié remplies de neige', 'Pendant la chute de neige', 'Une partie de la neige est tombée avant, l’autre après.'], ['pleines', 'presque effacées par la neige', 'Avant 22\u00a0heures', 'Toute la neige est tombée par-dessus.']]), noms3 = mele(['blaireau', 'chevreuil', 'renard']);
    etats.slice(0, 2).forEach(function (s, j) {
      E.push({ v: { neige: { animal: noms3[j], etat: s[0] } }, q: 'Il a neigé de 22\u00a0heures à minuit. Les traces ' + { blaireau: 'du blaireau', chevreuil: 'du chevreuil', renard: 'du renard' }[noms3[j]] + ' sont ' + s[1] + '. Quand est-il passé ?', r: 'choix', choix: ['Avant 22\u00a0heures', 'Pendant la chute de neige', 'Après minuit'], long: true, bon: s[2], aide: 'La neige qui tombe remplit les traces déjà là. Combien de neige est tombée dans celles-ci ?', dit: s[3], ok: s[3] });
    });
    var bonds = entre(5, 9);
    E.push({ v: { bond: 1 }, q: 'À chaque bond, le lapin laisse 4 empreintes. Tu en comptes ' + bonds * 4 + '. Combien de bonds a-t-il faits ?', r: 'choix', choix: nombres(bonds, [bonds * 4 - 4, bonds + 1, bonds - 1, bonds * 2], ''), bon: String(bonds), aide: 'Fais des groupes de 4 empreintes : 4, 8, 12…', dit: bonds * 4 + ' ÷ 4 = ' + bonds + '.', ok: bonds + ' × 4 = ' + bonds * 4 + '. Un groupe de 4 empreintes, c’est un bond.' });
    var vit = tire([6, 8, 10]), dur = tire([[0.5, 'une demi-heure', 'La moitié'], [1.5, 'une heure et demie', 'Une fois et demie']]);
    E.push({ v: { piste: 'renard' }, q: 'Le renard trotte à ' + vit + '\u00a0km par heure. Quelle distance fait-il en ' + dur[1] + ' ?', r: 'choix', choix: nombres(vit * dur[0], [vit, vit * 2, vit * (2 - dur[0]), vit + 1], 'km'), bon: virgule(vit * dur[0]) + '\u00a0km', aide: 'En une heure, il fait ' + vit + '\u00a0km. En une demi-heure, il en fait la moitié.', dit: 'Une demi-heure : ' + virgule(vit / 2) + '\u00a0km.' + (dur[0] > 1 ? ' Une heure de plus : ' + vit + '\u00a0km.' : ''), ok: dur[0] > 1 ? vit + ' + ' + vit / 2 + ' = ' + virgule(vit * 1.5) + '\u00a0km.' : 'La moitié de ' + vit + '\u00a0km, c’est ' + virgule(vit / 2) + '\u00a0km.' });
    return E;
  }
  var NOMS2 = { chevreuil: 'le chevreuil', sanglier: 'le sanglier', cerf: 'le cerf' };
  function liste2(l) { return l.map(function (x, i) { return i ? NOMS[x] : maj(NOMS[x]); }).join(', puis ') + '.'; }

  /* ---------- les dessins propres à cette série ---------- */
  var feuilles = {
    chene: '<path d="M50 96V74" stroke="#6b4a2e" stroke-width="4" stroke-linecap="round"/><path d="M50 82C36 86 32 76 36 70 22 72 18 60 28 55 14 50 16 36 30 37 22 24 34 16 42 23 42 8 58 8 58 23 66 16 78 24 70 37 84 36 86 50 72 55 82 60 78 72 64 70 68 76 64 86 50 82Z" fill="#6cab45"/><path d="M50 82V22M50 68 34 60M50 68 66 60M50 50 30 44M50 50 70 44M50 34 38 26M50 34 62 26" stroke="#3f7a2c" stroke-width="2" fill="none" stroke-linecap="round"/>',
    erable: '<path d="M50 98V72" stroke="#a4502e" stroke-width="3.6" stroke-linecap="round"/><path d="M50 74 30 80 32 70 12 66 22 58 4 38 22 40 22 28 38 40 36 20 44 24 50 4 56 24 64 20 62 40 78 28 78 40 96 38 78 58 88 66 68 70 70 80Z" fill="#7dbb4a" stroke="#7dbb4a" stroke-width="2" stroke-linejoin="round"/><path d="M50 74V14M50 74 12 42M50 74 88 42M50 74 22 66M50 74 78 66" stroke="#467f2c" stroke-width="2" fill="none" stroke-linecap="round"/>',
    hetre: '<path d="M50 98V82" stroke="#6b4a2e" stroke-width="3.6" stroke-linecap="round"/><path d="M50 84C40 84 35 80 31 74 25 68 23 62 24 55 22 48 25 40 29 34 33 26 40 18 50 6 60 18 67 26 71 34 75 40 78 48 76 55 77 62 75 68 69 74 65 80 60 84 50 84Z" fill="#7cbf52"/><path d="M50 84V14M50 74 32 62M50 74 68 62M50 60 28 48M50 60 72 48M50 46 32 34M50 46 68 34M50 32 41 24M50 32 59 24" stroke="#478a33" stroke-width="2" fill="none" stroke-linecap="round"/>',
    bouleau: '', chataignier: '', frene: '', marronnier: '', pin: '', epicea: ''
  };
  function dents(cx, y0, y1, demi, n, d) { // une feuille à dents : demi(t) donne la demi-largeur, t de 0 (pointe) à 1 (tige)
    var g = '', r = [], k, t, x; for (k = 1; k <= n; k++) { t = k / (n + 1); x = demi(t); var y = y0 + (y1 - y0) * t; r.push([x + d, y + (y1 - y0) / (n + 1) * -.25, x - d * .4, y + (y1 - y0) / (n + 1) * .3]); }
    g = 'M' + cx + ' ' + y0; r.forEach(function (p) { g += 'L' + (cx + p[0]).toFixed(1) + ' ' + p[1].toFixed(1) + 'L' + (cx + p[2]).toFixed(1) + ' ' + p[3].toFixed(1); }); g += 'L' + cx + ' ' + y1; r.reverse().forEach(function (p) { g += 'L' + (cx - p[2]).toFixed(1) + ' ' + p[3].toFixed(1) + 'L' + (cx - p[0]).toFixed(1) + ' ' + p[1].toFixed(1); }); return g + 'Z';
  }
  function nervures(cx, y0, y1, demi, n) { var s = 'M' + cx + ' ' + y1 + 'V' + (y0 + 6); for (var k = 2; k <= n; k++) { var t = k / (n + 1), y = y0 + (y1 - y0) * t, x = demi(t) * .8; s += 'M' + cx + ' ' + (y + 7).toFixed(1) + 'L' + (cx - x).toFixed(1) + ' ' + y.toFixed(1) + 'M' + cx + ' ' + (y + 7).toFixed(1) + 'L' + (cx + x).toFixed(1) + ' ' + y.toFixed(1); } return s; }
  var dB = function (t) { return t < .68 ? 34 * Math.pow(t / .68, .85) : 34 * (1 - (t - .68) / .32 * .75); }, dC = function (t) { return 15 * Math.pow(Math.sin(Math.PI * Math.min(.97, t * .94 + .03)), .7); };
  feuilles.bouleau = '<path d="M50 98V78" stroke="#6b4a2e" stroke-width="3.4" stroke-linecap="round"/><path d="' + dents(50, 10, 82, dB, 9, 3.4) + '" fill="#8cc63f" stroke="#8cc63f" stroke-width="1.6" stroke-linejoin="round"/><path d="' + nervures(50, 10, 82, dB, 6) + '" stroke="#4f8a24" stroke-width="1.8" fill="none" stroke-linecap="round"/>';
  feuilles.chataignier = '<path d="M50 99V88" stroke="#6b4a2e" stroke-width="3.4" stroke-linecap="round"/><path d="' + dents(50, 3, 90, dC, 13, 3.4) + '" fill="#62a83f" stroke="#62a83f" stroke-width="1.4" stroke-linejoin="round"/><path d="' + nervures(50, 3, 90, dC, 11) + '" stroke="#34701f" stroke-width="1.5" fill="none" stroke-linecap="round"/>';
  (function () {
    var f = function (x, y, a, l, w, c) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + a + ')"><path d="M0 0C' + w + ' ' + -l * .3 + ' ' + w * .8 + ' ' + -l * .75 + ' 0 ' + -l + ' ' + -w * .8 + ' ' + -l * .75 + ' ' + -w + ' ' + -l * .3 + ' 0 0Z" fill="' + c + '"/><path d="M0 0V' + -l * .85 + '" stroke="#3b7a2a" stroke-width="1.4" stroke-linecap="round"/></g>'; }, s, k;
    s = '<path d="M50 98V26" stroke="#5e8a3a" stroke-width="3" stroke-linecap="round"/>' + f(50, 28, 0, 25, 8, '#6cb04a'); [36, 50, 64, 78].forEach(function (y) { s += f(50, y, -66, 36, 8, '#6cb04a') + f(50, y, 66, 36, 8, '#77ba52'); }); feuilles.frene = s;
    s = '<path d="M50 99V62" stroke="#8a6a3a" stroke-width="3.6" stroke-linecap="round"/>'; [[-112, 32, 9], [112, 32, 9], [-74, 44, 12], [74, 44, 12], [-37, 52, 14], [37, 52, 14], [0, 57, 15]].forEach(function (p, i) { s += f(50, 62, p[0], p[1], p[2], i % 2 ? '#5fa344' : '#6bb04c'); }); feuilles.marronnier = s;
    s = '<path d="M50 98Q48 50 50 22" stroke="#8a5f3a" stroke-width="6" fill="none" stroke-linecap="round"/>'; for (k = 0; k < 6; k++) { var y = 86 - k * 12, g = k % 2 ? 1 : -1; s += '<path d="M50 ' + y + 'l' + g * 5 + ' -3" stroke="#5a3d24" stroke-width="5" stroke-linecap="round"/><path d="M' + (50 + g * 5) + ' ' + (y - 3) + 'l' + g * 38 + ' -20M' + (50 + g * 5) + ' ' + (y - 3) + 'l' + g * 28 + ' -32" stroke="' + (k % 3 ? '#2f7d5a' : '#3b8f68') + '" stroke-width="3" stroke-linecap="round"/>'; } s += '<path d="M50 22 42 2M50 22 58 2" stroke="#3b8f68" stroke-width="3" stroke-linecap="round"/>'; feuilles.pin = s;
    s = '<path d="M50 98V14" stroke="#9a6a3c" stroke-width="5" stroke-linecap="round"/>'; for (k = 0; k < 13; k++) { var z = 92 - k * 6.4; s += '<path d="M50 ' + z.toFixed(1) + 'l-19 -10M50 ' + (z - 3).toFixed(1) + 'l19 -10" stroke="' + (k % 2 ? '#2c6b3f' : '#37804c') + '" stroke-width="3" stroke-linecap="round"/>'; } s += '<path d="M50 14V3M50 16 43 6M50 16 57 6" stroke="#37804c" stroke-width="3" stroke-linecap="round"/>'; feuilles.epicea = s;
  })();
  var svg = function (l, h, dedans, classe) { return '<svg class="' + classe + '" viewBox="0 0 ' + l + ' ' + h + '" aria-hidden="true">' + dedans + '</svg>'; };

  // la carotte de bois : l'écorce à gauche, le cœur à droite ; chaque cerne est clair puis se termine par une bande foncée, du côté de l'écorce
  function dessinBois(o) {
    var L = 600, X0 = 46, X1 = 566, tot = o.larg.reduce(function (a, b) { return a + b; }, 0), u = (X1 - X0) / tot, x = X0, s = '', centre = [], arc = function (x) { return 'M' + (x + 26) .toFixed(1) + ' 58Q' + x.toFixed(1) + ' 115 ' + (x + 26).toFixed(1) + ' 172'; };
    s += '<clipPath id="c-bois"><rect x="14" y="58" width="572" height="114" rx="14"/></clipPath><g clip-path="url(#c-bois)"><rect x="14" y="58" width="572" height="114" fill="#e9c78f"/>';
    o.larg.forEach(function (w, i) { var l = w * u; centre.push(x + 13 + l / 2); s += '<path class="cerne" d="' + arc(x + 3.5) + '" fill="none" stroke="#9a5f2d" stroke-width="7"/><path d="' + arc(x + 9) + '" fill="none" stroke="#c89455" stroke-width="4"/>'; if (o.feu === i) s += '<path d="M' + (x + 26 - 13 + l * .3).toFixed(1) + ' 84q' + (l * .5).toFixed(1) + ' 26 0 58" fill="none" stroke="#1f1712" stroke-width="' + (l * .45).toFixed(1) + '" stroke-linecap="round"/>'; x += l; });
    s += '<path d="M0 50H' + (X0 + 26) + 'Q' + X0 + ' 115 ' + (X0 + 26) + ' 180H0Z" fill="#6b4a33"/><path d="M26 58l-6 30 8 26-8 28 8 30M44 58l-8 28 6 30-6 26 8 30" fill="none" stroke="#4d3423" stroke-width="4"/></g><rect x="14" y="58" width="572" height="114" rx="14" fill="none" stroke="#3a2a1e" stroke-width="5"/>';
    (o.marques || []).forEach(function (m) { var c = centre[m[1]] + 3; s += '<path d="M' + (c - 9).toFixed(1) + ' 42h18l-9 14Z" fill="#c23b22"/><circle cx="' + c.toFixed(1) + '" cy="24" r="21" fill="#c23b22"/><text x="' + c.toFixed(1) + '" y="33" text-anchor="middle" font-size="27" font-weight="800" fill="#fff">' + m[0] + '</text>'; });
    s += '<text x="14" y="204" font-size="25" font-weight="800" fill="#3a2a1e">Écorce</text><text x="586" y="204" text-anchor="end" font-size="25" font-weight="800" fill="#3a2a1e">Cœur</text>';
    return svg(L, 214, s, 'dessin bois');
  }
  // haut et bas de l'encre de chaque trace, dans son cadre de 100 (sabots seuls, sans les gardes)
  var BORNES = { chevreuil: [8, 89], cerf: [8, 90], sanglier: [6, 71] };
  function dessinRegle(o, D) {
    var u = 42, x0 = 24, b = BORNES[o.animal], e = o.long * u / (b[1] - b[0]), xa = x0 + o.de * u, xb = xa + o.long * u, s = '', k;
    s += '<rect x="4" y="4" width="592" height="236" rx="18" fill="#a87a4b"/><path d="M30 40q60 14 120 0M420 214q70-12 140 2M60 206q30 8 70 0" stroke="#8d6239" stroke-width="5" fill="none" stroke-linecap="round"/>';
    s += '<g color="#4a2d19" fill="currentColor" transform="matrix(0 ' + (e * .78).toFixed(4) + ' ' + e.toFixed(4) + ' 0 ' + (xa - b[0] * e).toFixed(2) + ' ' + (122 - 50 * e * .78).toFixed(2) + ')">' + D.empreinteBrute(o.animal) + '</g>';
    s += '<path d="M' + xa + ' 20V252M' + xb + ' 20V252" stroke="#fff6d8" stroke-width="3.5" stroke-dasharray="9 7"/>';
    s += '<rect x="' + (x0 - 16) + '" y="250" width="' + (13 * u + 32) + '" height="76" rx="8" fill="#f8d873" stroke="#3a2a1e" stroke-width="4"/>';
    for (k = 0; k <= 26; k++) s += '<path d="M' + (x0 + k * u / 2) + ' 252v' + (k % 2 ? 15 : 27) + '" stroke="#3a2a1e" stroke-width="' + (k % 2 ? 2.4 : 3.6) + '"/>' + (k % 2 ? '' : '<text x="' + (x0 + k * u / 2) + '" y="306" text-anchor="middle" font-size="25" font-weight="800" fill="#3a2a1e">' + k / 2 + '</text>');
    return svg(600, 332, s, 'dessin regle');
  }
  function sol(neige, dedans, h) { return svg(600, h || 260, '<rect x="4" y="4" width="592" height="' + ((h || 260) - 8) + '" rx="22" fill="' + (neige ? '#eef4fd' : '#a87a4b') + '"/><path d="M40 34q80 14 160 0M380 ' + ((h || 260) - 28) + 'q80-12 170 2" stroke="' + (neige ? '#d3e0f3' : '#8d6239') + '" stroke-width="6" fill="none" stroke-linecap="round"/>' + dedans, 'dessin sol'); }
  function trace(D, a, x, y, t, rot, plus) { return '<g ' + (plus || '') + ' transform="translate(' + x + ' ' + y + ') rotate(' + rot + ') scale(' + t / 100 + ') translate(-50 -50)">' + D.empreinteBrute(a) + '</g>'; }
  function dessiner(v, D) {
    var s = '', k;
    if (v.cle) return v.cle === 'feuille' ? svg(100, 100, feuilles[v.x], 'dessin feuille') : D.objet(v.x);
    if (v.cernes) return dessinBois(v.cernes);
    if (v.regle) return dessinRegle(v.regle, D);
    if (v.croise) { // la trace du dessous est abîmée par celle du dessus : la neige tassée autour l'efface
      var bas = v.croise[0], haut = v.croise[1], gros = { renard: 150, lapin: 190 };
      s = trace(D, bas, 250, 134, gros[bas], 80, 'color="#8fa6cc" fill="currentColor"') + trace(D, haut, 350, 128, gros[haut], 12, 'color="#eef4fd" fill="currentColor" stroke="#eef4fd" stroke-width="16" stroke-linejoin="round"') + trace(D, haut, 350, 128, gros[haut], 12, 'color="#4f6a9c" fill="currentColor"');
      return sol(1, s);
    }
    if (v.neige) { for (k = 0; k < 4; k++) s += trace(D, v.neige.animal, 90 + k * 140, k % 2 ? 160 : 100, 104, 90, 'color="' + { nettes: '#4f6a9c', moitie: '#93abd2', pleines: '#ccdaf0' }[v.neige.etat] + '" fill="currentColor"'); if (v.neige.etat !== 'nettes') for (k = 0; k < 26; k++) s += '<circle cx="' + (30 + k * 83 % 540) + '" cy="' + (30 + k * 47 % 200) + '" r="' + (v.neige.etat === 'moitie' ? 6 : 8) + '" fill="#fff"/>'; return sol(1, s); }
    if (v.pas) { for (k = 0; k < 5; k++) s += trace(D, v.pas.animal, 60 + k * 120, k % 2 ? 150 : 96, 62, 90, 'color="#4a2d19" fill="currentColor"'); s += '<path d="M180 196v26M300 196v26M184 209h112M196 201l-12 8 12 8M284 201l12 8-12 8" stroke="#fff6d8" stroke-width="4" fill="none" stroke-linecap="round" stroke-linejoin="round"/><text x="312" y="219" font-size="30" font-weight="800" fill="#fff6d8">' + v.pas.cm + ' cm</text>'; return sol(0, s); }
    if (v.bond) { for (k = 0; k < 3; k++) s += trace(D, 'lapin', 110 + k * 190, 118, 118, 90, 'color="#4f6a9c" fill="currentColor"') + '<path d="M' + (48 + k * 190) + ' 200q62 26 124 0" stroke="#c23b22" stroke-width="4" fill="none" stroke-linecap="round"/><text x="' + (110 + k * 190) + '" y="244" text-anchor="middle" font-size="24" font-weight="800" fill="#c23b22">1 bond</text>'; return sol(1, s); }
    for (k = 0; k < 8; k++) s += trace(D, v.piste, 50 + k * 72, 130 + (k % 2 ? 9 : -9), 58, 90, 'color="#4f6a9c" fill="currentColor"'); return sol(1, s);
  }

  ENQUETES.forEach(function (q) { q.type = 'grand'; });
  var G = { ENQUETES: ENQUETES, ARBRES: ARBRES, BETES: BETES, RESEAUX: RESEAUX, PLANTES: PLANTES, NOMS: NOMS, TAILLES: TAILLES, COUPE: COUPE, fabriquer: fabriquer, dessiner: dessiner, feuilles: Object.keys(feuilles) };
  if (typeof module !== 'undefined' && module.exports) module.exports = G; else { window.Grands = G; window.Foret.ENQUETES['9'] = ENQUETES; }
})();
