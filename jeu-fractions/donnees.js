// La pizzeria des fractions : les activités, les défis et les règles. Aucun dessin ici, aucun écran :
// ce fichier se charge aussi dans node (verifier.js), qui rejoue tous les défis et vérifie chaque solution.
//   Fractions.ACT[age]              les activités, dans l'ordre
//   Fractions.defis(age, id, graine) cinq défis, toujours les mêmes pour une même graine
//   Fractions.init(d)               l'état de départ d'un défi
//   Fractions.juge(d, S)            { ok, aide, mot } : l'état S répond-il au défi d ?
//   Fractions.resoudre(d)           un état gagnant ; Fractions.faux(d) : des états voisins qui doivent être refusés
// Dans les textes, {3/4} est une fraction : elle s'écrit en étages à l'écran (Fractions.html) et se dit en mots (Fractions.voix).
(function (racine) {
  'use strict';
  var NB = '\u00a0';

  /* ───────── hasard rejouable ───────── */
  function alea(g) {
    var a = ((g >>> 0) + 0x9e3779b9) | 0;
    return function () { a = (a + 0x6D2B79F5) | 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; };
  }
  function pris(r, t) { return t[Math.floor(r() * t.length)]; }
  function melange(r, t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(r() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function pgcd(a, b) { while (b) { var t = a % b; a = b; b = t; } return a; }
  function cap(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function egal(a, b, c, d) { return a * d === c * b; }

  /* ───────── les mots ───────── */
  var NOMBRES = ['zéro', 'un', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze', 'douze', 'treize', 'quatorze', 'quinze', 'seize'];
  var PARTS = { 2: 'demi', 3: 'tiers', 4: 'quart', 6: 'sixième', 8: 'huitième', 5: 'cinquième', 10: 'dixième', 12: 'douzième', 100: 'centième', 1000: 'millième' };
  function mots(a, b) {
    if (b === 1) return NOMBRES[a] || String(a);
    return (NOMBRES[a] || a) + ' ' + PARTS[b] + (a > 1 && b !== 3 ? 's' : '');
  }
  var GARN = {
    olive: { un: 'une olive', des: 'olives', de: 'd’olives', f: 1 },
    tomate: { un: 'une tomate', des: 'tomates', de: 'de tomates', f: 1 },
    champi: { un: 'un champignon', des: 'champignons', de: 'de champignons', f: 0 },
    basilic: { un: 'une feuille de basilic', des: 'feuilles de basilic', de: 'de feuilles de basilic', f: 1 }
  };
  var RONDS = {
    pizza: { la: 'la pizza', une: 'une pizza', de: 'de pizza', dela: 'de la pizza', f: 1 },
    tarte: { la: 'la tarte', une: 'une tarte', de: 'de tarte', dela: 'de la tarte', f: 1 },
    gateau: { la: 'le gâteau', une: 'un gâteau', de: 'de gâteau', dela: 'du gâteau', f: 0 }
  };
  var AMIS = {
    chat: { le: 'le chat', au: 'au chat', du: 'du chat' },
    lapin: { le: 'le lapin', au: 'au lapin', du: 'du lapin' },
    ours: { le: 'l’ours', au: 'à l’ours', du: 'de l’ours' },
    renard: { le: 'le renard', au: 'au renard', du: 'du renard' }
  };
  var OBJETS = {
    pizza: { la: 'la pizza', forme: 'rond' }, pasteque: { la: 'la pastèque', forme: 'rond' }, gateau: { la: 'le gâteau', forme: 'rect' },
    baguette: { la: 'la baguette', forme: 'long' }, tartine: { la: 'la tartine', forme: 'carre' }
  };
  function entier(s) { return RONDS[s].f ? 'entière' : 'entier'; }

  // {a/b} : à l'écran, une fraction en étages ; à l'oreille, des mots
  function html(t) {
    return String(t).replace(/\{(\d+)\/(\d+)\}/g, function (x, a, b) { return '<span class="fr" role="img" aria-label="' + mots(+a, +b) + '"><b>' + a + '</b><b>' + b + '</b></span>'; });
  }
  function voix(t) {
    return String(t).replace(/<[^>]+>/g, '')
      .replace(/\{1\/2\} (de |du |des |d’)/g, 'la moitié $1')
      .replace(/\{(\d+)\/(\d+)\}/g, function (x, a, b) { return mots(+a, +b); })
      .replace(/ que un /g, ' qu’un ').replace(/(^|[ \u00a0])1 (?=part[ .])/g, '$1une ').replace(/[ \u00a0]\+[ \u00a0]/g, ' plus ').replace(/[ \u00a0]\u2212[ \u00a0]/g, ' moins ').replace(/[ \u00a0]×[ \u00a0]/g, ' fois ').replace(/[ \u00a0]÷[ \u00a0]/g, ' divisé par ').replace(/[ \u00a0]%/g, ' pour cent').replace(/ de un /g, ' d’un ').replace(/ = /g, ' égale ').replace(/«\u00a0=\u00a0»/g, 'égal');
  }

  /* ───────── les activités ───────── */
  var ACT = {
    4: [
      { id: 'partage', nom: 'Un pour toi, un pour moi' },
      { id: 'coupe', nom: 'Couper en deux' },
      { id: 'moitie', nom: 'Entier ou moitié' + NB + '?' },
      { id: 'repare', nom: 'La pizza en morceaux' },
      { id: 'juste', nom: 'Juste ou pas juste' + NB + '?' },
      { id: 'autant', nom: 'Autant que Pipo' }
    ],
    7: [
      { id: 'parts', nom: 'Moitié, tiers, quart' },
      { id: 'lire', nom: 'Lire et écrire une fraction' },
      { id: 'commande', nom: 'Les commandes' },
      { id: 'comparer', nom: 'Qui en a le plus' + NB + '?' },
      { id: 'addition', nom: 'Additionner des parts' },
      { id: 'quantite', nom: 'Une fraction des olives' },
      { id: 'equiv', nom: 'Autant, autrement' },
      { id: 'bande', nom: 'La bande graduée' }
    ]
  };

  // Les grandes recettes : pour un joueur de 9 ans et plus, ou quand la carte de 7 ans est finie. Elles suivent ACT[7].
  var GRANDS = [
    { id: 'grandtas', nom: 'Trois quarts de 60' },
    { id: 'plusquun', nom: 'Plus qu’une pizza' },
    { id: 'compagrand', nom: 'Comparer sans dessin' },
    { id: 'simple', nom: 'La même, plus simple' },
    { id: 'partsdiff', nom: 'Des parts différentes' },
    { id: 'virgule', nom: 'Fraction ou virgule' + NB + '?' },
    { id: 'pourcent', nom: 'Pour cent' },
    { id: 'morceau', nom: 'Un morceau de morceau' }
  ];
  // Une marche par année d'école (K52) : ce qui manquait, du CP au CM2. Elles suivent les grandes recettes (les parties déjà gagnées restent les mêmes).
  var NEUVES = [
    { id: 'moitiedes', nom: 'La moitié du bol' }, { id: 'amis4', nom: 'Trois amis, quatre amis' }, { id: 'double', nom: 'Deux fois plus' }, { id: 'combien', nom: 'Combien chacun' + NB + '?' }, { id: 'paquets', nom: 'Combien de pizzas' + NB + '?' }, { id: 'moitienb', nom: 'La moitié, le double' },
    { id: 'motsfrac', nom: 'Le haut et le bas' }, { id: 'compun', nom: 'La plus grande part' }, { id: 'mange', nom: 'Il en mange, il en reste' }, { id: 'complete', nom: 'Ce qui manque' },
    { id: 'mesure', nom: 'Mesurer la baguette' }, { id: 'ranger', nom: 'Ranger les fractions' }, { id: 'addquart', nom: 'Un demi et un quart' },
    { id: 'droite', nom: 'Plus loin que 1' }, { id: 'egales', nom: 'Couper plus petit' }, { id: 'rangerun', nom: 'Plus ou moins que 1' }, { id: 'sommegrande', nom: 'Ajouter, enlever' }, { id: 'dixiemes', nom: 'Dixièmes et centièmes' }, { id: 'decimale', nom: 'D’où vient la virgule' },
    { id: 'fois', nom: 'Trois fois trois quarts' }, { id: 'milliemes', nom: 'Les millièmes' }
  ];
  // Les six marches : ★ (sans lecture), puis une par année d'école, du CP au CM2. Tout est ouvert.
  var MARCHES = [
    ['partage', 'coupe', 'moitie', 'repare', 'juste', 'autant'],
    ['moitiedes', 'amis4', 'double', 'combien', 'paquets', 'moitienb'],
    ['parts', 'lire', 'motsfrac', 'commande', 'compun', 'addition', 'mange', 'complete'],
    ['comparer', 'equiv', 'mesure', 'bande', 'ranger', 'addquart'],
    ['plusquun', 'droite', 'egales', 'rangerun', 'sommegrande', 'dixiemes', 'decimale', 'virgule'],
    ['quantite', 'grandtas', 'simple', 'compagrand', 'partsdiff', 'fois', 'milliemes', 'pourcent', 'morceau']
  ];
  function ageDe(m) { return m ? 7 : 4; }
  function etape(m) { return MARCHES[m].map(function (id) { return liste(ageDe(m)).filter(function (a) { return a.id === id; })[0]; }); }
  // la marche proposée en entrant par une porte : d'après le niveau du joueur (rien sans joueur), puis la suivante quand elle est finie
  function marche0(age, cran, finie) {
    var m; if (+age === 4 && (!cran && !finie(0) || cran > 0 && (cran < 5 || cran < 6 && !finie(0)))) return 0;
    m = cran >= 10.5 ? 5 : cran >= 9 ? 4 : cran >= 8 ? 3 : cran >= 7 ? 2 : 1; while (m < 5 && finie(m)) m++; return m;
  }
  // l'âge où chaque activité de la première marche devient naturelle, dans l'ordre (pour Joueurs.avance)
  var DES = { 4: [3, 3.4, 4.1, 4.4, 4.7, 5] };
  function liste(age) { return +age === 7 ? ACT[7].concat(GRANDS, NEUVES) : ACT[age]; }

  /* ───────── les défis de chaque activité ───────── */
  var GEN = {};
  function deuxAmis(r, k) { return melange(r, Object.keys(AMIS)).slice(0, k || 2); }
  function listeAmis(t) { return t.length === 2 ? AMIS[t[0]].le + ' et ' + AMIS[t[1]].le : AMIS[t[0]].le + ', ' + AMIS[t[1]].le + ' et ' + AMIS[t[2]].le; }

  // 4 ans — distribuer : tout le monde en a autant
  GEN.partage = function (r) {
    var conf = [[4, 2], [6, 2], [8, 2], [6, 3], r() < 0.5 ? [10, 2] : [9, 3]], sortes = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var s = sortes[k % sortes.length], amis = deuxAmis(r, c[1]), g = GARN[s];
      var dit = k === 0 ? (g.f ? 'Une' : 'Un') + ' pour toi, ' + (g.f ? 'une' : 'un') + ' pour moi' + NB + '! Partage les ' + c[0] + ' ' + g.des + ' entre ' + listeAmis(amis) + '.'
        : c[1] === 3 ? 'Ils sont trois' + NB + '! Partage les ' + c[0] + ' ' + g.des + '. Tout le monde doit en avoir autant.'
          : 'Partage les ' + c[0] + ' ' + g.des + ' entre ' + listeAmis(amis) + '. Chacun doit en avoir autant.';
      return { type: 'partage', sorte: s, total: c[0], amis: amis, dit: dit };
    });
  };

  // 4 ans — couper en deux moitiés pareilles
  GEN.coupe = function (r) {
    var objets = ['pizza'].concat(melange(r, ['gateau', 'baguette', 'tartine', 'pasteque']));
    return objets.map(function (o, k) {
      var sens = k >= 3 && o !== 'baguette' ? 'h' : 'v', depart = pris(r, [0, 1, 5, 6]);
      var dit = k === 0 ? 'Coupe ' + OBJETS[o].la + ' en deux moitiés pareilles. Glisse le couteau au milieu, puis touche le bouton «' + NB + 'Couper' + NB + '».'
        : 'Coupe ' + OBJETS[o].la + ' en deux moitiés pareilles.';
      return { type: 'coupe', plus: k ? 'Glisse le couteau, puis touche le bouton.' : '', objet: o, sens: sens, pas: 7, depart: depart, dit: dit };
    });
  };

  // 4 ans — reconnaître l'entier, la moitié, le partage au milieu
  function carteRond(s, a, b) { return { f: 'rond', sorte: s, num: a, den: b }; }
  GEN.moitie = function (r) {
    var s = melange(r, Object.keys(RONDS)), t = [];
    function defi(cartes, bon, dit) {
      var ordre = melange(r, cartes.map(function (c, i) { return i; }));
      t.push({ type: 'choisir', cartes: ordre.map(function (i) { return cartes[i]; }), bon: ordre.indexOf(bon), dit: dit, but: 'part' });
    }
    defi([carteRond(s[0], 1, 1), carteRond(s[0], 1, 2), carteRond(s[0], 1, 4)], 0, 'Touche ' + RONDS[s[0]].la + ' ' + entier(s[0]) + '.');
    defi([carteRond(s[0], 1, 1), carteRond(s[0], 1, 2), carteRond(s[0], 1, 4)], 1, 'Touche la moitié ' + RONDS[s[0]].dela + '.');
    defi([carteRond(s[1], 3, 4), carteRond(s[1], 1, 2), carteRond(s[1], 1, 4)], 1, 'Touche la moitié ' + RONDS[s[1]].dela + '.');
    var mauvais = melange(r, [1, 2, 4, 5]).slice(0, 2);
    defi([{ f: 'coupe', sorte: s[2], pos: 3 }, { f: 'coupe', sorte: s[2], pos: mauvais[0] }, { f: 'coupe', sorte: s[2], pos: mauvais[1] }], 0, 'Touche ' + RONDS[s[2]].la + ' coupé' + (RONDS[s[2]].f ? 'e' : '') + ' en deux moitiés pareilles.');
    t[t.length - 1].but = 'coupe';
    var bon = r() < 0.5 ? 0 : 1;
    defi([carteRond(s[2], 1, 1), carteRond(s[0], 1, 2), carteRond(s[2], 1, 4)], bon, bon === 0 ? 'Touche ' + RONDS[s[2]].la + ' ' + entier(s[2]) + '.' : 'Touche la moitié ' + RONDS[s[0]].dela + '.');
    return t;
  };

  // 4 ans — recomposer : deux moitiés, quatre quarts
  GEN.repare = function (r) {
    var s = melange(r, Object.keys(RONDS)), conf = [[[s[0], 2]], [[s[1], 4]], [[s[0], 2], [s[2], 2]], [[s[2], 4], [s[1], 2]], [[s[0], 4], [s[1], 3]]];
    return conf.map(function (c, k) {
      var plats = c.map(function (p) { return { sorte: p[0], n: p[1] }; }), pieces = [];
      plats.forEach(function (p, i) { for (var j = 0; j < p.n; j++) pieces.push({ plat: i, k: j }); });
      var un = plats.length === 1, p0 = plats[0];
      var dit = un ? cap(RONDS[p0.sorte].la) + ' est en morceaux' + NB + '! Remets les ' + NOMBRES[p0.n] + (p0.n === 2 ? ' moitiés' : ' parts') + ' dans le plat.'
        : 'Oh, tout est mélangé' + NB + '! Remets chaque part dans son plat.';
      return { type: 'recompose', plats: plats, pieces: melange(r, pieces), dit: dit };
    });
  };

  // 4 ans — un partage est-il juste ?
  function cartePartage(r, juste, mode, amis) {
    var parts, s;
    if (mode === 'objets') {
      s = pris(r, Object.keys(GARN));
      if (juste) { var k = 2 + Math.floor(r() * 3); parts = amis.map(function () { return k; }); }
      else { var a = 3 + Math.floor(r() * 3), b = a - 1 - Math.floor(r() * 2); parts = r() < 0.5 ? [a, b] : [b, a]; if (amis.length === 3) parts.push(parts[0]); }
    } else {
      s = pris(r, Object.keys(RONDS));
      parts = juste ? [4, 4] : pris(r, [[6, 2], [2, 6], [5, 3], [3, 5]]);
    }
    return { f: 'partage', mode: mode, sorte: s, amis: amis, parts: parts };
  }
  GEN.juste = function (r) {
    var verites = melange(r, [true, false, r() < 0.5]), modes = ['objets', 'parts', 'objets'], t = [];
    verites.forEach(function (v, k) {
      var amis = deuxAmis(r), c = cartePartage(r, v, modes[k], amis);
      var quoi = c.mode === 'objets' ? 'des ' + GARN[c.sorte].des : RONDS[c.sorte].une;
      t.push({ type: 'juste', carte: c, dit: cap(listeAmis(amis)) + ' partagent ' + quoi + '. Est-ce que c’est juste' + NB + '?', plus: 'Touche la coche verte si c’est juste, la croix si ce n’est pas juste.' });
    });
    ['parts', 'objets'].forEach(function (mode) {
      var amis = deuxAmis(r), bon = Math.floor(r() * 3), cartes = [0, 1, 2].map(function (i) { return cartePartage(r, i === bon, mode, amis); });
      // deux cartes injustes ne doivent pas se ressembler trait pour trait
      if (String(cartes[(bon + 1) % 3].parts) === String(cartes[(bon + 2) % 3].parts)) cartes[(bon + 2) % 3].parts = cartes[(bon + 2) % 3].parts.slice().reverse();
      t.push({ type: 'choisir', cartes: cartes, bon: bon, dit: 'Touche le partage juste' + NB + ': celui où ' + listeAmis(amis) + ' en ont autant.', but: 'juste' });
    });
    return t;
  };

  // 4 ans — autant : garnir sa pizza comme celle de Pipo
  GEN.autant = function (r) {
    var s = melange(r, Object.keys(GARN));
    var conf = [[[s[0], 2]], [[s[1], 4]], [[s[2], 5]], [[s[0], 2], [s[3], 3]], [[s[1], 3], [s[2], 4]]];
    return conf.map(function (c, k) {
      var modele = {}, bols = c.map(function (x) { modele[x[0]] = x[1]; return x[0]; });
      if (k === 4) bols.push(s[0]);                              // un bol en trop : Pipo n'en a pas mis
      var dit = c.length === 1 ? 'Pipo a garni sa pizza. Mets autant ' + GARN[c[0][0]].de + ' sur la tienne, puis sonne la cloche.'
        : 'Fais la même pizza que Pipo' + NB + ': autant ' + GARN[c[0][0]].de + ', et autant ' + GARN[c[1][0]].de + '.';
      return { type: 'garnir', plus: k ? 'Puis sonne la cloche.' : '', modele: modele, bols: melange(r, bols), dit: dit };
    });
  };

  // 7 ans — couper en parts égales et servir une part, deux parts…
  var COUPE_MOTS = { 2: 'deux', 3: 'trois', 4: 'quatre', 6: 'six', 8: 'huit' };
  GEN.parts = function (r) {
    var s = melange(r, Object.keys(RONDS)), ordres = [[1, 2], [1, 4], [1, 3], [1, 8], pris(r, [[3, 4], [2, 3]])];
    return ordres.map(function (o, k) {
      var so = s[k % 3], ami = pris(r, Object.keys(AMIS)), R = RONDS[so];
      var dit = k === 0 ? 'Coupe ' + R.la + ' en deux parts égales, puis sers la moitié ' + AMIS[ami].au + '. Glisse la part dans son assiette et sonne la cloche.'
        : k < 4 ? 'Coupe ' + R.la + ' en ' + COUPE_MOTS[o[1]] + ' parts égales, puis sers un ' + PARTS[o[1]] + ' ' + AMIS[ami].au + '.'
          : cap(AMIS[ami].le) + ' a très faim' + NB + '! Sers-lui ' + mots(o[0], o[1]) + ' ' + R.dela + '.';
      return { type: 'servir', sorte: so, num: o[0], den: o[1], coupes: [2, 3, 4, 8], fixe: 0, ami: ami, dit: dit };
    });
  };

  // 7 ans — lire puis écrire une fraction
  function vue(r, num, den) { return r() < 0.5 ? { f: 'rond', sorte: pris(r, Object.keys(RONDS)), num: num, den: den } : { f: 'barre', num: num, den: den }; }
  function quoiVue(v) { return v.f === 'rond' ? RONDS[v.sorte].dela : 'de la tablette de chocolat'; }
  GEN.lire = function (r) {
    var t = [], paires = [pris(r, [[1, 4], [3, 4], [1, 3], [2, 3]]), pris(r, [[3, 8], [5, 8], [1, 6], [5, 6]]), pris(r, [[1, 2], [1, 3], [3, 4]]), pris(r, [[2, 6], [5, 8], [7, 8], [4, 6]]), pris(r, [[3, 8], [1, 8], [5, 6], [2, 8]])];
    paires.forEach(function (p, k) {
      var v = vue(r, p[0], p[1]), a = p[0], b = p[1];
      if (k < 2) {
        var autres = [[b - a, b], [a, { 2: 3, 3: 4, 4: 6, 6: 8, 8: 6 }[b]], [a, b - a], [a + 1, b], [1, b]].filter(function (x) { return x[0] > 0 && [2, 3, 4, 6, 8].indexOf(x[1]) >= 0 && x[0] <= x[1] && !egal(x[0], x[1], a, b); }), garde = [];
        autres.forEach(function (x) { if (garde.length < k + 2 && !garde.some(function (y) { return egal(x[0], x[1], y[0], y[1]); })) garde.push(x); });
        var choix = melange(r, [[a, b]].concat(garde)), bon = 0;
        choix.forEach(function (x, i) { if (x[0] === a && x[1] === b) bon = i; });
        t.push({ type: 'qcm', vue: v, num: a, den: b, choix: choix, bon: bon, dit: 'Quelle fraction ' + quoiVue(v) + ' reste-t-il' + NB + '?' });
      } else {
        t.push({ type: 'ecrire', vue: v, num: a, den: b, dit: k === 2 ? 'Écris la fraction ' + quoiVue(v) + ' qui reste. En haut, les parts qui restent' + NB + '; en bas, toutes les parts.' : 'Écris la fraction ' + quoiVue(v) + ' qui reste.' });
      }
    });
    return t;
  };

  // 7 ans — servir une commande écrite
  GEN.commande = function (r) {
    var s = melange(r, Object.keys(RONDS)), ordres = [pris(r, [[3, 4], [2, 3]]), pris(r, [[3, 8], [5, 8]]), pris(r, [[5, 6], [2, 6]]), pris(r, [[7, 8], [2, 4]]), pris(r, [[4, 6], [6, 8]])];
    return ordres.map(function (o, k) {
      var so = s[k % 3], ami = pris(r, Object.keys(AMIS));
      var dit = k === 0 ? 'Une commande' + NB + '! Sers {' + o[0] + '/' + o[1] + '} ' + RONDS[so].dela + ' ' + AMIS[ami].au + '. Choisis d’abord en combien de parts couper.'
        : 'Commande ' + AMIS[ami].du + NB + ': {' + o[0] + '/' + o[1] + '} ' + RONDS[so].dela + '.';
      return { type: 'servir', sorte: so, num: o[0], den: o[1], coupes: [2, 3, 4, 6, 8], fixe: 0, ami: ami, dit: dit };
    });
  };

  // 7 ans — comparer deux fractions
  GEN.comparer = function (r) {
    var niveaux = [
      [[[1, 4], [3, 4]], [[2, 8], [5, 8]], [[1, 3], [2, 3]], [[5, 6], [2, 6]]],
      [[[1, 2], [1, 4]], [[1, 3], [1, 8]], [[1, 2], [1, 3]], [[3, 4], [3, 8]]],
      [[[1, 2], [2, 4]], [[2, 8], [1, 4]], [[1, 3], [2, 6]], [[3, 4], [6, 8]]],
      [[[3, 8], [1, 2]], [[5, 8], [1, 2]], [[2, 3], [1, 2]], [[1, 4], [1, 2]]],
      [[[5, 6], [2, 6]], [[3, 8], [7, 8]], [[1, 2], [1, 8]], [[1, 6], [1, 3]]]   // sans dessin : même nombre de parts, ou une seule part
    ];
    return niveaux.map(function (n, k) {
      var p = pris(r, n), amis = deuxAmis(r); if (r() < 0.5) p = [p[1], p[0]];
      var dit = k === 0 ? 'Qui a la plus grande part' + NB + '? Touche-la. Si les deux parts sont égales, touche le signe «' + NB + '=' + NB + '».'
        : k === 4 ? 'Sans les dessins, cette fois' + NB + '! Qui a la plus grande part, ' + AMIS[amis[0]].le + ' ou ' + AMIS[amis[1]].le + NB + '? Ou bien «' + NB + '=' + NB + '»' + NB + '?'
          : 'Qui a la plus grande part, ' + AMIS[amis[0]].le + ' ou ' + AMIS[amis[1]].le + NB + '? S’ils en ont autant, touche «' + NB + '=' + NB + '».';
      return { type: 'comparer', g: p[0], dr: p[1], amis: amis, vue: k < 2 ? 'rond' : k < 4 ? 'barre' : '', sorte: pris(r, Object.keys(RONDS)), dit: dit };
    });
  };

  // 7 ans — la fraction d'une quantité
  GEN.quantite = function (r) {
    var conf = [pris(r, [[1, 2, 6], [1, 2, 8], [1, 2, 10]]), pris(r, [[1, 3, 6], [1, 4, 8], [1, 3, 9]]), pris(r, [[1, 4, 12], [1, 3, 12], [1, 2, 12]]), pris(r, [[2, 3, 6], [2, 3, 9], [2, 3, 12]]), pris(r, [[3, 4, 8], [3, 4, 12]])];
    var sortes = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var s = sortes[k % sortes.length], g = GARN[s];
      var dit = k === 0 ? 'Il y a ' + c[2] + ' ' + g.des + '. Mets-en {1/2} sur la pizza, puis sonne la cloche.'.replace('{1/2}', 'la moitié')
        : 'Mets {' + c[0] + '/' + c[1] + '} des ' + c[2] + ' ' + g.des + ' sur la pizza.';
      return { type: 'quantite', sorte: s, total: c[2], num: c[0], den: c[1], dit: dit };
    });
  };

  // 7 ans — fractions équivalentes : la même quantité, avec d'autres parts
  GEN.equiv = function (r) {
    var conf = [pris(r, [[1, 2, 4], [1, 2, 8]]), pris(r, [[1, 4, 8], [1, 3, 6]]), pris(r, [[3, 4, 8], [2, 3, 6]]), pris(r, [[1, 2, 6], [2, 4, 8]]), pris(r, [[4, 8, 2], [6, 8, 4], [4, 6, 3], [2, 6, 3]])];
    var s = melange(r, Object.keys(RONDS));
    return conf.map(function (c, k) {
      var so = s[k % 3], amis = deuxAmis(r), R = RONDS[so], f = '{' + c[0] + '/' + c[1] + '}';
      var dit = k === 0 ? 'Pipo a servi ' + f + ' ' + R.dela + ' ' + AMIS[amis[0]].au + '. Sers-en autant ' + AMIS[amis[1]].au + NB + ': ta part doit être aussi grande, mais ' + (R.f ? 'ta ' : 'ton ') + R.la.replace(/^l[ea] /, '') + ' est coupé' + (R.f ? 'e' : '') + ' en ' + c[2] + '.'
        : cap(AMIS[amis[0]].le) + ' a ' + f + ' ' + R.dela + '. Sers-en autant ' + AMIS[amis[1]].au + ', avec des ' + PARTS[c[2]] + (c[2] === 3 ? '' : 's') + '.';
      return { type: 'servir', sorte: so, num: c[0], den: c[1], coupes: null, fixe: c[2], modele: true, ami: amis[1], ami2: amis[0], dit: dit };
    });
  };

  // 7 ans — additionner des fractions de même dénominateur
  GEN.addition = function (r) {
    var conf = [pris(r, [[1, 2, 4], [1, 1, 4]]), pris(r, [[1, 3, 8], [2, 3, 8]]), pris(r, [[1, 4, 6], [2, 3, 6], [1, 1, 3]]), pris(r, [[3, 4, 8], [5, 2, 8], [2, 4, 8]]), pris(r, [[3, 5, 8], [1, 3, 4], [2, 4, 6]])];
    var s = melange(r, Object.keys(RONDS));
    return conf.map(function (c, k) {
      var so = s[k % 3], a = r() < 0.5 ? c[0] : c[1], b = c[0] + c[1] - a, f = '{' + a + '/' + c[2] + '}' + NB + '+' + NB + '{' + b + '/' + c[2] + '}';
      var dit = k === 0 ? 'Rassemble toutes les parts dans le grand plat, puis écris combien ça fait' + NB + ': ' + f : 'Rassemble les parts, puis écris la somme' + NB + ': ' + f;
      return { type: 'addition', sorte: so, a: a, b: b, den: c[2], dit: dit };
    });
  };

  // 7 ans — placer une fraction sur la bande graduée
  GEN.bande = function (r) {
    var conf = [pris(r, [[3, 4, 4, 1], [1, 4, 4, 1]]), pris(r, [[5, 8, 8, 1], [3, 8, 8, 1], [7, 8, 8, 1]]), pris(r, [[2, 3, 3, 1], [5, 6, 6, 1], [1, 3, 3, 1]]), pris(r, [[1, 2, 4, 1], [1, 2, 8, 1], [1, 4, 8, 1], [1, 3, 6, 1]]), pris(r, [[5, 4, 4, 2], [6, 4, 4, 2], [7, 4, 4, 2]])];
    return conf.map(function (c, k) {
      var f = '{' + c[0] + '/' + c[1] + '}';
      var dit = k === 0 ? 'Voici une pizza longue, de 0 à 1. Fais rouler la roulette jusqu’à ' + f + ', puis sonne la cloche.'
        : k === 3 ? 'Place la roulette sur ' + f + '. Attention, la bande est coupée en ' + PARTS[c[2]] + (c[2] === 3 ? '' : 's') + NB + '!'
          : k === 4 ? 'Défi' + NB + '! Place la roulette sur ' + f + '. C’est plus grand que 1.' : 'Place la roulette sur ' + f + '.';
      return { type: 'bande', num: c[0], den: c[1], grad: c[2], max: c[3], dit: dit };
    });
  };

  /* ───────── les grandes recettes, 9 à 12 ans ─────────
     Deux sortes de défis en plus : « nombre » (un nombre à écrire, d.rep) et « calcul » (une fraction à écrire, d.num sur d.den ;
     d.exact : c'est cette écriture-là qu'il faut). d.aide et d.mot : l'aide après une erreur, et le mot de la fin. */
  function fr(a, b) { return '{' + a + '/' + b + '}'; }
  function desParts(b) { return PARTS[b] + (b === 3 ? '' : 's'); }
  function ppcm(a, b) { return a * b / pgcd(a, b); }
  function virg(x) { return String(x).replace('.', ','); }
  GEN.grandtas = function (r) {
    var conf = [pris(r, [[1, 4, 60], [1, 5, 50], [1, 3, 45], [1, 6, 42]]), pris(r, [[3, 4, 40], [2, 3, 30], [3, 4, 60]]), pris(r, [[2, 5, 50], [3, 5, 40], [4, 5, 60], [2, 3, 75]]), pris(r, [[5, 6, 42], [3, 8, 64], [5, 8, 56], [7, 10, 90]]), pris(r, [[7, 8, 96], [5, 6, 90], [3, 4, 100], [4, 5, 150], [5, 12, 60]])];
    var s = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var a = c[0], b = c[1], t = c[2], g = GARN[s[k % 4]], u = t / b;
      return { type: 'nombre', num: a, den: b, total: t, rep: a * u, vue: { f: 'tas', num: a, den: b, total: t }, dit: 'Il y a ' + t + ' ' + g.des + '. Pipo en prend ' + fr(a, b) + '. Combien en prend-il' + NB + '?',
        aide: a === 1 ? 'Partage ' + t + ' en ' + b + ' paquets égaux, et garde un seul paquet.' : 'D’abord ' + fr(1, b) + ' de ' + t + NB + ': ' + t + NB + '÷' + NB + b + ' = ' + u + '. Ensuite, prends ' + NOMBRES[a] + ' paquets.',
        mot: t + NB + '÷' + NB + b + ' = ' + u + (a > 1 ? ', et ' + a + NB + '×' + NB + u + ' = ' + a * u : '') + '.' };
    });
  };
  GEN.plusquun = function (r) {
    var s = melange(r, Object.keys(RONDS)), c = [pris(r, [[5, 4], [7, 4], [3, 2]]), pris(r, [[5, 3], [11, 8], [7, 6], [8, 3]]), pris(r, [[9, 4], [7, 3], [13, 6], [5, 2]]), pris(r, [[5, 3], [7, 4], [7, 5], [5, 2]]), pris(r, [[11, 4], [8, 3], [13, 5], [15, 8], [11, 6]])];
    return c.map(function (x, k) {
      var a = x[0], b = x[1], e = Math.floor(a / b), q = a - e * b, R = RONDS[s[k % 3]], les = R.la.replace(/^l[ea] /, '').replace(/u$/, 'ux').replace(/a$|e$/, '$&s'), v = { f: 'ronds', sorte: s[k % 3], num: a, den: b }, ent = e > 1 ? NOMBRES[e] + ' ' + les : R.une;
      if (k < 2) return { type: 'calcul', num: a, den: b, vue: v, dit: 'Il y a plus d’' + R.une + NB + '! Quelle fraction ' + R.de + ' vois-tu' + NB + '?', aide: 'En bas, les parts d’' + R.une + ' ' + entier(s[k % 3]) + NB + ': ' + b + '. En haut, toutes les parts que tu vois.', mot: fr(a, b) + ', c’est ' + ent + ' et ' + fr(q, b) + '.' };
      if (k === 2) { v.cache = 1; v.t = [a, b]; return { type: 'nombre', num: a, den: b, rep: e, vue: v, dit: 'Avec ' + fr(a, b) + ' ' + R.de + ', combien peut-on faire de ' + les + ' ' + (R.f ? 'entières' : 'entiers') + NB + '?', aide: 'Il faut ' + b + ' ' + desParts(b) + ' pour faire ' + R.une + ' ' + entier(s[k % 3]) + '. Combien de fois ' + b + ' dans ' + a + NB + '?', mot: fr(a, b) + ', c’est ' + ent + ' et ' + fr(q, b) + '.' }; }
      v.cache = 1; v.t = [q, b]; v.e = e;
      return { type: 'calcul', num: a, den: b, vue: v, dit: 'Écris en une seule fraction' + NB + ': ' + ent + ' et ' + fr(q, b) + '.', aide: cap(R.une) + ' ' + entier(s[k % 3]) + ', c’est ' + fr(b, b) + '. Compte tous les ' + desParts(b) + '.', mot: e * b + ' et ' + q + ', ça fait ' + a + ' ' + desParts(b) + NB + ': ' + fr(a, b) + '.' };
    });
  };
  GEN.compagrand = function (r) {
    var niveaux = [
      [[[3, 5], [3, 10]], [[5, 6], [5, 12]], [[7, 8], [7, 10]], [[2, 3], [2, 5]]],
      [[[5, 12], [1, 2]], [[3, 5], [1, 2]], [[7, 12], [1, 2]], [[4, 10], [1, 2]]],
      [[[5, 8], [3, 4]], [[7, 10], [4, 5]], [[5, 12], [1, 3]], [[5, 6], [2, 3]]],
      [[[4, 6], [8, 12]], [[6, 10], [3, 5]], [[9, 12], [3, 4]], [[4, 5], [8, 10]]],
      [[[3, 4], [7, 12]], [[5, 6], [9, 12]], [[2, 5], [3, 10]], [[7, 12], [2, 3]], [[7, 8], [3, 4]]]
    ];
    return niveaux.map(function (n, k) {
      var p = pris(r, n), amis = deuxAmis(r); if (r() < 0.5) p = [p[1], p[0]];
      var a = p[0], b = p[1], m = ppcm(a[1], b[1]), aide = a[0] === b[0] ? 'Le même nombre de parts, mais pas la même taille' + NB + ': plus on coupe, plus les parts sont petites.' : k === 1 ? 'La moitié de ' + (a[1] === 2 ? b[1] : a[1]) + ', c’est ' + virg((a[1] === 2 ? b[1] : a[1]) / 2) + '. Est-ce qu’il y a plus que la moitié des parts' + NB + '?'
        : 'Compare avec les mêmes parts' + NB + ': ' + [a, b].filter(function (f) { return f[1] !== m; }).map(function (f) { return m <= 12 ? fr(f[0], f[1]) + ' = ' + fr(f[0] * m / f[1], m) : 'il manque ' + fr(f[1] - f[0], f[1]) + ' pour aller de ' + fr(f[0], f[1]) + ' à 1'; }).join(', et ') + '.';
      return { type: 'comparer', g: a, dr: b, amis: amis, vue: '', sorte: 'pizza', aide: aide, dit: 'Qui a la plus grande part, ' + AMIS[amis[0]].le + ' ou ' + AMIS[amis[1]].le + NB + '? S’ils en ont autant, touche «' + NB + '=' + NB + '».' };
    });
  };
  GEN.simple = function (r) {
    var conf = [pris(r, [[6, 8, 2], [4, 6, 2], [2, 8, 2]]), pris(r, [[4, 10, 2], [6, 10, 2], [8, 12, 4]]), pris(r, [[3, 12, 3], [10, 12, 2], [5, 10, 5]]), pris(r, [[8, 10, 2], [2, 12, 2], [2, 6, 2]]), pris(r, [[6, 12, 6], [4, 8, 4], [9, 12, 3], [4, 12, 4]])];
    return conf.map(function (c, k) {
      var a = c[0], b = c[1], f = c[2], A = a / f, B = b / f;
      return { type: 'calcul', num: A, den: B, exact: 1, vue: { f: 'egale', num: a, den: b }, dit: k < 3 ? 'Écris ' + fr(a, b) + ' avec des ' + desParts(B) + '.' : 'Simplifie ' + fr(a, b) + ' le plus possible.',
        aide: k < 3 ? 'Pour passer de ' + b + ' à ' + B + ' parts, on divise par ' + f + '. Fais pareil en haut.' : 'Cherche le plus grand nombre qui divise à la fois ' + a + ' et ' + b + '. Ici, c’est ' + f + '.', mot: fr(a, b) + ' = ' + fr(A, B) + '.' };
    });
  };
  // au programme du CM2 : l'un des dénominateurs est un multiple de l'autre
  GEN.partsdiff = function (r) { return deuxFractions([pris(r, [[1, 2, 1, 4], [1, 2, 3, 8], [1, 2, 1, 6]]), pris(r, [[1, 3, 1, 6], [2, 3, 1, 6], [3, 4, 1, 8], [1, 5, 3, 10]]), pris(r, [[3, 4, 1, 2, 1], [5, 6, 1, 3, 1], [7, 8, 1, 4, 1], [9, 10, 2, 5, 1]]), pris(r, [[1, 3, 5, 12], [1, 4, 5, 12], [2, 5, 3, 10]]), pris(r, [[3, 10, 1, 2], [11, 12, 2, 3, 1], [11, 12, 3, 4, 1], [5, 4, 3, 8, 1], [7, 6, 2, 3, 1]])]); };
  function deuxFractions(conf) {
    return conf.map(function (c) {
      var a = c[0], b = c[1], x = c[2], y = c[3], moins = c[4] ? 1 : 0, m = ppcm(b, y), A = a * m / b, X = x * m / y, s = moins ? A - X : A + X, op = NB + (moins ? '\u2212' : '+') + NB, ch = [[a, b, A], [x, y, X]].filter(function (q) { return q[1] !== m; }).map(function (q) { return fr(q[0], q[1]) + ' = ' + fr(q[2], m); });
      return { type: 'calcul', num: s, den: m, op: moins, a: [a, b], b: [x, y], vue: { f: 'deux', a: [a, b], b: [x, y], op: moins, m: m }, dit: 'Combien font ' + fr(a, b) + op + fr(x, y) + NB + '? Attention, les parts n’ont pas la même taille.', aide: 'Coupe tout en ' + desParts(m) + NB + ': ' + ch.join(', et ') + '.', mot: fr(A, m) + op + fr(X, m) + ' = ' + fr(s, m) + '.' };
    });
  };
  GEN.virgule = function (r) {
    var petits = [[1, 2], [1, 4], [3, 4], [1, 5], [2, 5], [3, 5], [4, 5], [1, 10], [3, 10], [7, 10], [9, 10]], gros = [[3, 2], [5, 4], [7, 4], [5, 2], [9, 4], [7, 5], [6, 5], [2, 5], [1, 4]];
    var conf = [pris(r, [[1, 2], [1, 4]]), pris(r, [[1, 10], [3, 10], [7, 10], [9, 10]]), pris(r, [[3, 4], [1, 5], [2, 5]]), pris(r, [[3, 5], [4, 5]]), pris(r, [[3, 2], [5, 4], [7, 4], [5, 2], [6, 5]])];
    return conf.map(function (c, k) {
      var a = c[0], b = c[1], d = virg(a / b), choix = melange(r, [c].concat(melange(r, (k < 4 ? petits : gros).filter(function (x) { return x !== c && !egal(x[0], x[1], a, b); })).slice(0, 3))), bon = 0;
      choix.forEach(function (x, i) { if (x[0] === a && x[1] === b) bon = i; });
      return { type: 'qcm', vue: { f: 'mot', num: a, den: b, t: d }, num: a, den: b, choix: choix, bon: bon, dit: 'Quelle fraction est égale à ' + d + NB + '?', aide: a > b ? 'Enlève d’abord les entiers. Et souviens-toi' + NB + ': {1/2} = 0,5, {1/4} = 0,25 et {1/5} = 0,2.' : 'Souviens-toi' + NB + ': {1/2} = 0,5, {1/4} = 0,25, {1/5} = 0,2 et {1/10} = 0,1.', mot: fr(a, b) + ' = ' + d + '.' };
    });
  };
  GEN.pourcent = function (r) {
    var conf = [pris(r, [[50, 80], [50, 120], [50, 60]]), pris(r, [[10, 90], [10, 150], [10, 70]]), pris(r, [[25, 60], [25, 80], [25, 40], [20, 50]]), pris(r, [[30, 80], [20, 150], [75, 40], [75, 80], [70, 50], [60, 40]]), pris(r, [[10, 30], [25, 20], [20, 15], [50, 18], [25, 16], [30, 20]])], s = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var p = c[0], t = c[1], g = pgcd(p, 100), a = p / g, b = 100 / g, x = t * p / 100, u = t / b, P = p + NB + '%';
      var etapes = P + ', c’est ' + fr(a, b) + NB + ': ' + t + NB + '÷' + NB + b + ' = ' + u + (a > 1 ? ', et ' + a + NB + '×' + NB + u + ' = ' + x : '');
      return { type: 'nombre', num: a, den: b, total: t, pct: p, moins: k === 4 ? 1 : 0, rep: k === 4 ? t - x : x, vue: { f: 'tas', num: a, den: b, total: t },
        dit: k === 4 ? 'Une pizza coûte ' + t + ' euros. Aujourd’hui, elle coûte ' + P + ' de moins. Quel est son nouveau prix' + NB + '?' : 'Il y a ' + t + ' ' + GARN[s[k]].des + '. Pipo en prend ' + P + '. Combien en prend-il' + NB + '?',
        aide: P + ', c’est ' + fr(a, b) + '. ' + (k === 4 ? 'Cherche la baisse, puis enlève-la du prix.' : 'Partage ' + t + ' en ' + b + ' paquets égaux.'), mot: etapes + (k === 4 ? '. Et ' + t + NB + '\u2212' + NB + x + ' = ' + (t - x) : '') + '.' };
    });
  };
  GEN.morceau = function (r) {
    var conf = [pris(r, [[1, 2, 1, 2], [1, 2, 1, 3], [1, 2, 1, 4]]), pris(r, [[1, 3, 1, 4], [1, 4, 1, 2], [1, 3, 1, 2], [1, 5, 1, 2]]), pris(r, [[2, 3, 1, 2], [3, 4, 1, 2], [2, 3, 1, 4], [3, 4, 1, 3]]), pris(r, [[1, 2, 3, 4], [1, 2, 5, 6], [1, 2, 2, 3], [1, 4, 2, 3]]), pris(r, [[3, 4, 2, 3], [2, 3, 3, 4], [2, 5, 1, 2], [4, 5, 1, 2]])];
    return conf.map(function (c, k) {
      var a = c[0], b = c[1], x = c[2], y = c[3], ami = pris(r, Object.keys(AMIS));
      return { type: 'calcul', num: a * x, den: b * y, a: [a, b], b: [x, y], vue: { f: 'aire', a: [a, b], b: [x, y] }, dit: 'Il reste ' + fr(a, b) + ' d’un gâteau. ' + cap(AMIS[ami].le) + ' mange ' + fr(x, y) + ' de ce reste. Quelle fraction du gâteau entier est-ce' + NB + '?',
        aide: 'Le gâteau entier ferait ' + b * y + ' petites parts égales' + NB + ': c’est le nombre du bas. En haut, compte les parts mangées.', mot: fr(x, y) + ' de ' + fr(a, b) + ', c’est ' + fr(a * x, b * y) + '.' };
    });
  };

  /* ───────── une marche par année d'école (K52) : ce qui manquait, du CP au CM2 ─────────
     Au CP, aucune fraction écrite : la moitié, le double, le partage. d.fin : la phrase de la fin, quand celle du type parlerait de fractions. */
  GEN.moitiedes = function (r) {
    var sortes = melange(r, Object.keys(GARN));
    return [4, 6, 8, 10, 12].map(function (t, k) {
      var s = sortes[k % 4], g = GARN[s];
      return { type: 'quantite', sorte: s, total: t, num: 1, den: 2, fin: 'La moitié de ' + t + ', c’est ' + t / 2 + '.', dit: k === 0 ? 'Il y a ' + t + ' ' + g.des + '. Mets-en la moitié sur la pizza, puis sonne la cloche.' : 'Mets la moitié des ' + t + ' ' + g.des + ' sur la pizza.' };
    });
  };
  GEN.amis4 = function (r) {
    var conf = [pris(r, [[9, 3], [6, 3]]), [8, 4], [12, 3], [10, 2], [12, 4]], sortes = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var s = sortes[k % 4], n = c[1];
      return { type: 'partage', sorte: s, total: c[0], amis: deuxAmis(r, n), fin: c[0] + ' partagé en ' + n + ', ça fait ' + c[0] / n + ' pour chacun.', dit: 'Ils sont ' + NOMBRES[n] + NB + '! Partage les ' + c[0] + ' ' + GARN[s].des + '. Tout le monde doit en avoir autant.' };
    });
  };
  GEN.double = function (r) {
    var s = melange(r, Object.keys(GARN)), conf = [[[s[0], 2]], [[s[1], 3]], [[s[2], 1], [s[3], 2]], [[s[2], 4]], [[s[0], 3], [s[1], 1]]];
    return conf.map(function (c, k) {
      var modele = {}, vu = {}, bols = c.map(function (x) { vu[x[0]] = x[1]; modele[x[0]] = 2 * x[1]; return x[0]; }), n = c[0][1];
      return { type: 'garnir', plus: k ? 'Puis sonne la cloche.' : '', modele: modele, vu: vu, bols: melange(r, bols), fin: c.length === 1 ? 'Le double de ' + n + ', c’est ' + 2 * n + '.' : 'Tu as mis le double de chaque garniture.',
        dit: c.length === 1 ? 'Pipo a mis ' + n + ' ' + GARN[c[0][0]].des + '. Mets-en deux fois plus sur ta pizza' + NB + ': le double.' : 'Pour chaque garniture, mets deux fois plus que Pipo.' };
    });
  };
  GEN.combien = function (r) {
    var conf = [pris(r, [[6, 2], [8, 2], [10, 2]]), pris(r, [[9, 3], [12, 3], [6, 3]]), pris(r, [[15, 3], [12, 4], [16, 4], [8, 4]]), pris(r, [[20, 4], [18, 3], [20, 5], [15, 5]]), pris(r, [[30, 5], [24, 4], [30, 3], [25, 5], [28, 4]])], s = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var t = c[0], n = c[1], g = GARN[s[k % 4]];
      return { type: 'nombre', rep: t / n, vue: { f: 'plats', t: t, n: n, sorte: s[k % 4] }, dit: 'Pipo partage ' + t + ' ' + g.des + ' dans ' + n + ' assiettes. Il en met autant dans chacune. Combien par assiette' + NB + '?',
        aide: 'Regarde' + NB + ': toutes les assiettes en ont autant. Compte dans une seule assiette.', mot: t + ' partagé en ' + n + ', ça fait ' + t / n + ' par assiette.' };
    });
  };
  GEN.paquets = function (r) {
    var conf = [pris(r, [[6, 2], [8, 2], [10, 2]]), pris(r, [[9, 3], [12, 3], [6, 3]]), pris(r, [[10, 5], [15, 5], [20, 5]]), pris(r, [[16, 4], [20, 4], [24, 4]]), pris(r, [[18, 3], [24, 6], [30, 5], [21, 3], [30, 10]])], s = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var t = c[0], p = c[1], g = GARN[s[k % 4]];
      return { type: 'nombre', rep: t / p, vue: { f: 'plats', t: t, n: t / p, sorte: s[k % 4], secret: 1 }, dit: 'Il y a ' + t + ' ' + g.des + '. Pipo en met ' + p + ' sur chaque pizza. Combien de pizzas peut-il garnir' + NB + '?',
        aide: 'Regarde' + NB + ': on fait des paquets de ' + p + '. Compte les paquets.', mot: 'Dans ' + t + ', il y a ' + t / p + ' paquets de ' + p + '.' };
    });
  };
  GEN.moitienb = function (r) {
    var conf = [[1, pris(r, [8, 10, 12])], [0, pris(r, [4, 5, 6])], [1, pris(r, [14, 16, 18, 20])], [0, pris(r, [7, 8, 9, 10])], [1, pris(r, [22, 24, 26, 30])]], s = melange(r, Object.keys(GARN));
    return conf.map(function (c, k) {
      var n = c[1], so = s[k % 4], g = GARN[so];
      return c[0] ? { type: 'nombre', rep: n / 2, vue: { f: 'plats', t: n, n: 2, sorte: so }, dit: 'Il y a ' + n + ' ' + g.des + '. Pipo en prend la moitié. Combien en prend-il' + NB + '?', aide: 'Regarde' + NB + ': on fait deux tas pareils. La moitié, c’est un seul tas.', mot: 'La moitié de ' + n + ', c’est ' + n / 2 + '.' }
        : { type: 'nombre', rep: 2 * n, vue: { f: 'plats', t: 2 * n, n: 2, sorte: so, servi: 1 }, dit: 'Il y a ' + n + ' ' + g.des + ' dans chaque assiette. Combien y en a-t-il en tout' + NB + '?', aide: 'Le double, c’est deux fois la même chose' + NB + ': ' + n + ' et encore ' + n + '.', mot: 'Le double de ' + n + ', c’est ' + 2 * n + '.' };
    });
  };

  // CE1 — numérateur, dénominateur ; comparer des parts pareilles ou une seule part ; enlever ; compléter
  function choisirFrac(r, bon, autres, max) {
    var t = [bon]; autres.forEach(function (x) { if (t.length < (max || 4) && x[0] > 0 && PARTS[x[1]] && !t.some(function (y) { return egal(x[0], x[1], y[0], y[1]); })) t.push(x); });
    t = melange(r, t); return { choix: t, bon: t.indexOf(bon) };
  }
  GEN.motsfrac = function (r) {
    var HAUT = 'Le numérateur est en haut' + NB + ': il compte les parts que l’on prend.', BAS = 'Le dénominateur est en bas' + NB + ': il dit en combien de parts on a tout coupé.';
    function lit(f) { return { f: f, v: 'texte', aide: 'En haut, le nombre de parts' + NB + ': ' + f[0] + '. En bas, toutes les parts' + NB + ': des ' + desParts(f[1]) + ', c’est ' + f[1] + '.', dit: 'Touche la fraction «' + NB + mots(f[0], f[1]) + NB + '».', autres: [[f[1] - f[0], f[1]], [f[0], f[1] === 4 ? 6 : 4], [1, f[1]], [f[0], 8]] }; }
    var l = [lit(pris(r, [[3, 4], [2, 3], [5, 6]])),
      pris(r, [{ f: [3, 8], d: 8, autres: [[8, 10], [5, 6], [1, 4]] }, { f: [1, 6], d: 6, autres: [[6, 8], [3, 4], [2, 5]] }, { f: [3, 4], d: 4, autres: [[4, 5], [4, 6], [3, 8]] }]),
      pris(r, [{ f: [3, 5], n: 3, autres: [[1, 3], [2, 3], [5, 8]] }, { f: [5, 8], n: 5, autres: [[1, 5], [4, 5], [3, 8]] }, { f: [2, 3], n: 2, autres: [[1, 2], [3, 4], [1, 3]] }]),
      lit(pris(r, [[5, 8], [7, 10], [4, 5], [3, 10]])),
      pris(r, [{ f: [5, 6], n: 5, d: 6, autres: [[5, 8], [1, 6], [6, 10]] }, { f: [2, 5], n: 2, d: 5, autres: [[2, 3], [3, 5], [5, 8]] }, { f: [3, 10], n: 3, d: 10, autres: [[3, 8], [7, 10], [1, 3]] }])];
    return l.map(function (q, k) {
      var f = q.f, c = choisirFrac(r, f, q.autres), v = q.v ? { f: 'texte', t: mots(f[0], f[1]), num: f[0], den: f[1] } : { f: 'noms', num: f[0], den: f[1], cache: k > 2 ? 1 : 0 };
      return { type: 'qcm', vue: v, num: f[0], den: f[1], choix: c.choix, bon: c.bon, dit: q.dit || (q.n && q.d ? 'Touche la fraction qui a ' + q.n + ' au numérateur et ' + q.d + ' au dénominateur.' : q.d ? 'Touche la fraction dont le dénominateur est ' + q.d + '.' : 'Touche la fraction dont le numérateur est ' + q.n + '.'),
        aide: q.aide || (q.n && q.d ? 'Le numérateur est en haut, le dénominateur est en bas.' : q.d ? BAS : HAUT), mot: 'Le numérateur est ' + f[0] + ', le dénominateur est ' + f[1] + '.' };
    });
  };
  GEN.compun = function (r) {
    var niveaux = [[[[1, 4], [3, 4]], [[2, 5], [4, 5]], [[5, 6], [2, 6]]], [[[1, 2], [1, 4]], [[1, 3], [1, 8]], [[1, 2], [1, 3]]], [[[3, 8], [5, 8]], [[7, 10], [4, 10]], [[2, 6], [3, 6]]], [[[1, 5], [1, 10]], [[1, 6], [1, 3]], [[1, 4], [1, 5]]], [[[1, 6], [1, 8]], [[5, 8], [7, 8]], [[1, 10], [1, 3]], [[9, 10], [6, 10]]]];
    return niveaux.map(function (n, k) {
      var p = pris(r, n), amis = deuxAmis(r); if (r() < 0.5) p = [p[1], p[0]];
      return { type: 'comparer', g: p[0], dr: p[1], amis: amis, vue: k < 2 ? 'rond' : k < 4 ? 'barre' : '', sorte: pris(r, Object.keys(RONDS)),
        dit: k === 4 ? 'Sans les dessins, cette fois' + NB + '! Qui a la plus grande part, ' + AMIS[amis[0]].le + ' ou ' + AMIS[amis[1]].le + NB + '? Ou bien «' + NB + '=' + NB + '»' + NB + '?' : 'Qui a la plus grande part, ' + AMIS[amis[0]].le + ' ou ' + AMIS[amis[1]].le + NB + '? S’ils en ont autant, touche «' + NB + '=' + NB + '».' };
    });
  };
  GEN.mange = function (r) {
    var conf = [pris(r, [[3, 1, 4], [3, 2, 4]]), pris(r, [[5, 2, 6], [5, 3, 6], [4, 1, 5]]), pris(r, [[7, 3, 8], [6, 3, 8], [7, 4, 8]]), pris(r, [[2, 1, 3], [4, 2, 5], [6, 4, 8]]), pris(r, [[6, 5, 6], [8, 3, 8], [5, 2, 5]])], s = melange(r, Object.keys(RONDS));
    return conf.map(function (c, k) {
      var so = s[k % 3], ami = pris(r, Object.keys(AMIS)), R = RONDS[so], a = c[0], b = c[1], n = c[2], op = fr(a, n) + NB + '\u2212' + NB + fr(b, n);
      return { type: 'reste', sorte: so, a: a, b: b, den: n, ami: ami, dit: (k === 4 ? 'Il y a ' + R.une + ' ' + entier(so) + NB + ': ' + fr(n, n) + '. ' : 'Il y a ' + fr(a, n) + ' ' + R.dela + '. ') + cap(AMIS[ami].le) + ' en mange ' + fr(b, n) + '. Donne-lui ses parts, puis écris ce qui reste' + NB + ': ' + op };
    });
  };
  GEN.complete = function (r) {
    var conf = [pris(r, [[3, 4], [1, 4], [2, 3]]), pris(r, [[5, 8], [2, 6], [3, 5]]), pris(r, [[1, 3], [2, 5], [4, 5]]), pris(r, [[5, 6], [3, 8], [7, 8]]), pris(r, [[7, 10], [4, 10], [1, 8], [1, 10]])], s = melange(r, Object.keys(RONDS));
    return conf.map(function (c, k) {
      var a = c[0], b = c[1], m = b - a, so = s[k % 3], R = RONDS[so], ent = R.une + ' ' + entier(so);
      var d = { type: k < 2 ? 'qcm' : 'calcul', vue: { f: 'rond', sorte: so, num: a, den: b }, num: m, den: b, dit: 'Il y a ' + fr(a, b) + ' ' + R.dela + '. Quelle fraction manque-t-il pour faire ' + ent + NB + '?',
        aide: cap(ent) + ', c’est ' + fr(b, b) + '. Compte les places vides dans le plat.', mot: fr(a, b) + ' + ' + fr(m, b) + ' = ' + fr(b, b) + NB + ': ' + ent + '.' };
      if (k < 2) { var q = choisirFrac(r, [m, b], [[a, b], [m, b === 4 ? 8 : 4], [b, b], [1, b]], 3); d.choix = q.choix; d.bon = q.bon; }
      return d;
    });
  };

  // CE2 — mesurer au-delà de l'unité ; ranger ; ajouter et enlever des parts différentes, avec les dessins
  GEN.mesure = function (r) {
    var conf = [pris(r, [[3, 4], [2, 3]]), pris(r, [[5, 4], [3, 2], [7, 4]]), pris(r, [[4, 3], [5, 3]]), pris(r, [[9, 4], [5, 2], [7, 3]]), pris(r, [[9, 8], [11, 8], [7, 6], [11, 6]])];
    return conf.map(function (c, k) {
      var a = c[0], b = c[1], e = Math.floor(a / b), q = a - e * b;
      return { type: 'calcul', num: a, den: b, vue: { f: 'mesure', num: a, den: b }, dit: k ? 'Combien d’unités mesure la baguette' + NB + '? Écris une fraction.' : 'La bande verte mesure 1 unité. Quelle fraction de l’unité mesure la baguette' + NB + '?',
        aide: 'L’unité est coupée en ' + b + NB + ': chaque petit morceau mesure ' + fr(1, b) + '. Compte les morceaux sous la baguette.',
        mot: !e ? 'La baguette mesure ' + fr(a, b) + ' de l’unité.' : e === 1 ? fr(a, b) + ', c’est 1 unité et ' + fr(q, b) + '.' : fr(a, b) + ', c’est ' + e + ' unités et ' + fr(q, b) + '.' };
    });
  };
  function aRanger(r, conf, vues, aide) {
    return conf.map(function (c, k) {
      var t = melange(r, c), tri = c.slice().sort(function (x, y) { return x[0] / x[1] - y[0] / y[1]; }); if (String(t) === String(tri)) t.reverse();
      return { type: 'ranger', cartes: t, vue: k < vues ? 1 : 0, dit: k ? 'Range les fractions, de la plus petite à la plus grande.' : 'Range les fractions. Touche d’abord la plus petite, puis celle qui vient après.', aide: aide, fin: tri.map(function (x) { return fr(x[0], x[1]); }).join(', ') + NB + ': de la plus petite à la plus grande.' };
    });
  }
  GEN.ranger = function (r) {
    return aRanger(r, [pris(r, [[[1, 4], [2, 4], [3, 4]], [[1, 6], [3, 6], [5, 6]]]), pris(r, [[[1, 8], [1, 4], [1, 2]], [[1, 6], [1, 3], [1, 2]]]), pris(r, [[[1, 2], [3, 8], [3, 4]], [[1, 3], [5, 6], [1, 2]]]), pris(r, [[[2, 3], [1, 6], [1, 3], [5, 6]], [[1, 8], [1, 4], [5, 8], [3, 4]]]), pris(r, [[[1, 2], [1, 10], [7, 10], [1, 5]], [[2, 3], [1, 2], [1, 6], [1, 3]]])], 2, 'Regarde les bandes, puis touche la plus petite de celles qui restent.');
  };
  GEN.addquart = function (r) {
    return deuxFractions([pris(r, [[1, 2, 1, 4], [1, 4, 1, 2]]), pris(r, [[1, 4, 1, 8], [1, 3, 1, 6]]), pris(r, [[3, 4, 1, 2, 1], [1, 2, 1, 4, 1]]), pris(r, [[1, 2, 3, 8], [1, 2, 1, 8], [2, 3, 1, 6]]), pris(r, [[3, 4, 1, 8, 1], [5, 6, 1, 3, 1], [7, 8, 1, 2, 1]])]);
  };

  // CM1 — au-delà de 1, dixièmes et centièmes
  GEN.droite = function (r) {
    var conf = [pris(r, [[3, 2, 2, 3], [5, 2, 2, 3]]), pris(r, [[5, 3, 3, 2], [7, 3, 3, 3], [4, 3, 3, 3]]), pris(r, [[7, 4, 4, 2], [9, 4, 4, 3], [11, 4, 4, 3]]), pris(r, [[6, 5, 5, 2], [8, 5, 5, 2], [9, 5, 5, 2]]), pris(r, [[3, 2, 4, 3], [5, 2, 4, 3], [4, 3, 6, 2], [3, 2, 6, 2]])];
    return conf.map(function (c, k) { var f = fr(c[0], c[1]); return { type: 'bande', num: c[0], den: c[1], grad: c[2], max: c[3], dit: k === 4 ? 'Place la roulette sur ' + f + '. Attention, la bande est coupée en ' + desParts(c[2]) + NB + '!' : k ? 'Place la roulette sur ' + f + '.' : 'Chaque pizza longue vaut 1. Place la roulette sur ' + f + ', puis sonne la cloche.' }; });
  };
  GEN.egales = function (r) {
    var conf = [pris(r, [[1, 2, 6], [1, 2, 10], [1, 3, 6]]), pris(r, [[3, 4, 8], [2, 3, 6], [2, 5, 10]]), pris(r, [[2, 3, 12], [3, 4, 12], [1, 2, 12]]), pris(r, [[3, 2, 4], [5, 4, 8], [4, 3, 6]]), pris(r, [[5, 6, 12], [4, 5, 10], [7, 4, 8]])];
    return conf.map(function (c) {
      var a = c[0], b = c[1], n = c[2], f = n / b;
      return { type: 'calcul', num: a * f, den: n, exact: 1, vue: { f: 'egale', num: a, den: b, m: n }, dit: 'Écris ' + fr(a, b) + ' avec des ' + desParts(n) + '.', aide: 'Pour passer de ' + b + ' à ' + n + ' parts, on multiplie par ' + f + '. Fais pareil en haut.', mot: fr(a, b) + ' = ' + fr(a * f, n) + '.' };
    });
  };
  GEN.rangerun = function (r) {
    return aRanger(r, [pris(r, [[[3, 4], [4, 4], [5, 4]], [[2, 3], [3, 3], [4, 3]]]), pris(r, [[[1, 2], [5, 4], [3, 4]], [[2, 3], [3, 2], [1, 2]]]), pris(r, [[[5, 4], [7, 4], [3, 2]], [[4, 3], [5, 3], [3, 2]]]), pris(r, [[[7, 8], [9, 8], [1, 2], [3, 2]], [[2, 3], [4, 3], [5, 6], [7, 6]]]), pris(r, [[[9, 4], [2, 4], [7, 4], [3, 2]], [[5, 2], [2, 3], [7, 3], [3, 2]]])], 1,
      'Compare d’abord avec 1' + NB + ': si le haut est plus petit que le bas, la fraction est plus petite que 1. Ensuite, regarde les bandes.');
  };
  GEN.sommegrande = function (r) {
    var conf = [pris(r, [[3, 4, 2, 4], [2, 3, 2, 3]]), pris(r, [[5, 8, 6, 8], [5, 6, 2, 6], [7, 10, 6, 10]]), pris(r, [[7, 4, 2, 4, 1], [5, 3, 1, 3, 1], [7, 5, 3, 5, 1]]), pris(r, [[5, 4, 4, 4], [4, 3, 3, 3], [6, 5, 2, 5]]), pris(r, [[11, 8, 4, 8, 1], [9, 4, 6, 4, 1], [13, 10, 6, 10, 1]])];
    return conf.map(function (c) {
      var a = c[0], n = c[1], b = c[2], moins = c[4] ? 1 : 0, s = moins ? a - b : a + b, op = NB + (moins ? '\u2212' : '+') + NB;
      return { type: 'calcul', num: s, den: n, op: moins, vue: { f: 'deux', a: [a, n], b: [b, n], op: moins }, dit: 'Combien font ' + fr(a, n) + op + fr(b, n) + NB + '?', aide: 'Toutes les parts sont des ' + desParts(n) + NB + ': en bas, on garde ' + n + '. En haut, calcule ' + a + op + b + '.', mot: fr(a, n) + op + fr(b, n) + ' = ' + fr(s, n) + '.' };
    });
  };
  GEN.dixiemes = function (r) {
    var a = pris(r, [3, 7, 9, 6]), b = pris(r, [23, 37, 41, 68]), c = pris(r, [2, 4, 8]), d = pris(r, [5, 6, 9].filter(function (x) { return x !== a; })), e = pris(r, [1, 3, 5]), f = pris(r, [2, 8, 9]);
    return [
      { type: 'calcul', num: a, den: 10, vue: { f: 'cent', num: a, den: 10 }, dit: 'Ce gâteau est coupé en 10 bandes pareilles. Quelle fraction du gâteau est rouge' + NB + '?', aide: 'Il y a 10 bandes en tout' + NB + ': ce sont des dixièmes. Compte les bandes rouges.', mot: fr(a, 10) + ' du gâteau.' },
      { type: 'calcul', num: b, den: 100, vue: { f: 'cent', num: b, den: 100 }, dit: 'Maintenant, il est coupé en 100 petits carrés. Quelle fraction du gâteau est rouge' + NB + '?', aide: 'Ce sont des centièmes' + NB + ': en bas, il faut 100. Une bande entière, c’est 10 carrés.', mot: fr(b, 100) + ', c’est ' + fr(Math.floor(b / 10), 10) + ' et ' + fr(b % 10, 100) + '.' },
      { type: 'calcul', num: 10 * c, den: 100, exact: 1, vue: { f: 'cent', num: c, den: 10, m: 1 }, dit: 'Écris ' + fr(c, 10) + ' avec des centièmes.', aide: 'Dans une bande, il y a 10 petits carrés' + NB + ': ' + fr(1, 10) + ' = ' + fr(10, 100) + '.', mot: fr(c, 10) + ' = ' + fr(10 * c, 100) + '.' },
      { type: 'calcul', num: d, den: 10, exact: 1, vue: { f: 'cent', num: 10 * d, den: 100 }, dit: 'Écris ' + fr(10 * d, 100) + ' avec des dixièmes.', aide: '10 petits carrés font une bande' + NB + ': ' + fr(10, 100) + ' = ' + fr(1, 10) + '. Compte les bandes.', mot: fr(10 * d, 100) + ' = ' + fr(d, 10) + '.' },
      { type: 'calcul', num: 10 * e + f, den: 100, vue: { f: 'cent', num: 10 * e + f, den: 100 }, dit: 'Combien font ' + fr(e, 10) + NB + '+' + NB + fr(f, 100) + NB + '?', aide: 'Écris tout en centièmes' + NB + ': ' + fr(e, 10) + ' = ' + fr(10 * e, 100) + '.', mot: fr(10 * e, 100) + NB + '+' + NB + fr(f, 100) + ' = ' + fr(10 * e + f, 100) + '.' }
    ];
  };
  function enFraction(r, c, aide) {
    var a = c[0], b = c[1], d = virg(a / b), q = choisirFrac(r, [a, b], [[a, b / 10], [a, b === 1000 ? 100 : b * 10], c[2], c[3]].filter(function (x) { return x && PARTS[x[1]]; }));
    return { type: 'qcm', vue: { f: 'mot', num: a, den: b, t: d }, num: a, den: b, choix: q.choix, bon: q.bon, dit: 'Quelle fraction est égale à ' + d + NB + '?', aide: aide, mot: fr(a, b) + ' = ' + d + '.' };
  }
  GEN.decimale = function (r) {
    return [pris(r, [[3, 10, [1, 3], [3, 4]], [7, 10, [70, 10], [1, 8]]]), pris(r, [[37, 100, [3, 10], [7, 10]], [81, 100, [8, 10], [1, 8]]]), pris(r, [[5, 100, [1, 5], [50, 100]], [7, 100, [70, 100], [1, 10]]]), pris(r, [[23, 10, [2, 3], [3, 2]], [17, 10, [1, 10], [7, 10]]]), pris(r, [[145, 100, [45, 100], [5, 4]], [208, 100, [28, 100], [28, 10]]])].map(function (c) {
      return enFraction(r, [c[0], c[1], c[2], c[3]], 'Le premier chiffre après la virgule compte les dixièmes. Le deuxième compte les centièmes.'); });
  };

  // CM2 — un nombre de fois une fraction ; les millièmes
  GEN.fois = function (r) {
    var conf = [pris(r, [[2, 2, 5], [3, 1, 4], [2, 1, 3]]), pris(r, [[3, 2, 5], [4, 1, 5], [3, 1, 5]]), pris(r, [[3, 3, 4], [2, 5, 6], [4, 2, 3]]), pris(r, [[5, 2, 3], [4, 3, 8], [5, 3, 4]]), pris(r, [[6, 3, 4], [3, 7, 10], [6, 2, 5], [6, 5, 8]])];
    return conf.map(function (c) {
      var n = c[0], a = c[1], b = c[2];
      return { type: 'calcul', num: n * a, den: b, fois: n, vue: { f: 'fois', n: n, num: a, den: b }, dit: 'Pipo fait ' + n + ' grandes pizzas. Pour chacune, il verse ' + fr(a, b) + ' de litre de sauce. Combien de litres en tout' + NB + '? Écris une fraction.',
        aide: 'C’est ' + n + ' fois ' + fr(a, b) + '. En haut, calcule ' + n + NB + '×' + NB + a + '. En bas, on garde ' + b + NB + ': ce sont toujours des ' + desParts(b) + '.', mot: n + NB + '×' + NB + fr(a, b) + ' = ' + fr(n * a, b) + '.' };
    });
  };
  GEN.milliemes = function (r) {
    var A = 'Après la virgule, il y a d’abord les dixièmes, puis les centièmes, puis les millièmes.', c = pris(r, [3, 7, 9]), v = pris(r, [250, 125, 200, 750, 330]);
    return [enFraction(r, pris(r, [[375, 1000, [3, 100]], [125, 1000, [1, 2]], [643, 1000, [6, 100]]]), A), enFraction(r, pris(r, [[42, 1000, [42, 10]], [67, 1000, [67, 10]]]), A), enFraction(r, pris(r, [[8, 1000, [8, 10]], [5, 1000, [5, 10]]]), A),
      { type: 'calcul', num: 10 * c, den: 1000, exact: 1, vue: { f: 'frac', num: c, den: 100 }, dit: 'Écris ' + fr(c, 100) + ' avec des millièmes.', aide: 'Un centième, coupé en 10, donne 10 millièmes' + NB + ': ' + fr(1, 100) + ' = ' + fr(10, 1000) + '.', mot: fr(c, 100) + ' = ' + fr(10 * c, 1000) + '.' },
      { type: 'calcul', num: v, den: 1000, vue: { f: 'litre', num: v, den: 1000 }, dit: 'Dans un litre, il y a 1' + NB + '000 millilitres. Pipo verse ' + v + ' millilitres de lait. Quelle fraction du litre est-ce' + NB + '?', aide: 'Un millilitre, c’est ' + fr(1, 1000) + ' de litre. Combien de millilitres a-t-il versés' + NB + '?', mot: v + ' millilitres, c’est ' + fr(v, 1000) + ' de litre' + NB + ': ' + virg(v / 1000) + ' litre.' }];
  };

  // cran : le cran du joueur (Joueurs.difficulte), s'il y en a un. À trois ans : trois défis au lieu de cinq, et deux cartes au lieu de trois.
  function adoucir(d, r) {
    if (d.type !== 'choisir') return d;
    var non = pris(r, d.cartes.filter(function (c, i) { return i !== d.bon; })), oui = d.cartes[d.bon], g = r() < 0.5;
    d.cartes = g ? [oui, non] : [non, oui]; d.bon = g ? 0 : 1; return d;
  }
  function defis(age, id, graine, cran) {
    var num = 0; liste(age).forEach(function (a, i) { if (a.id === id) num = i; });
    var r = alea((graine | 0) * 31 + num * 7 + age);
    var t = GEN[id](r);
    if (+age === 4 && cran && cran < 4) t = (id === 'juste' ? [t[0], t[1], t[3]] : t.slice(0, 3)).map(function (d) { return adoucir(d, r); });
    return t.map(function (d, k) { d.act = id; d.k = k; return d; });
  }

  /* ───────── l'état de départ ───────── */
  function vide(n, v) { var t = []; for (var i = 0; i < n; i++) t.push(v); return t; }
  function init(d) {
    switch (d.type) {
      case 'partage': return { lieu: vide(d.total, -1), choisi: -1 };
      case 'coupe': return { pos: d.depart };
      case 'choisir': return { rep: -1, faux: {} };
      case 'juste': return { rep: null };
      case 'recompose': return { lieu: vide(d.pieces.length, -1) };
      case 'garnir': return { mis: [] };
      case 'servir': return { n: d.fixe || 0, k: 0 };
      case 'qcm': return { rep: -1, faux: {} };
      case 'ecrire': case 'calcul': return { haut: '', bas: '', actif: 'haut' };
      case 'nombre': return { haut: '', bas: '', actif: 'haut', seul: true };
      case 'comparer': return { rep: '', montre: false };
      case 'quantite': return { sur: vide(d.total, false), groupes: false };
      case 'addition': return { a: 0, b: 0, haut: '', bas: '', actif: 'haut' };
      case 'reste': return { k: 0, haut: '', bas: '', actif: 'haut' };
      case 'ranger': return { ordre: [] };
      case 'bande': return { pos: 0 };
    }
    return {};
  }

  /* ───────── le juge ───────── */
  function compte(t, v) { return t.filter(function (x) { return x === v; }).length; }
  function nomCarte(c) {
    if (c.f === 'coupe') return c.pos === 3 ? 'coupé au milieu' : 'un gros morceau et un petit morceau';
    var R = RONDS[c.sorte];
    if (c.num === c.den) return R.une + ' ' + entier(c.sorte);
    if (c.num * 2 === c.den) return 'une moitié ' + R.de;
    return c.num * 2 < c.den ? 'un petit morceau ' + R.de : 'un gros morceau ' + R.de;
  }
  function valeurCarte(c) {                       // pour reconnaître la bonne carte sans se fier à d.bon
    if (c.f === 'rond') return c.num + '/' + c.den + ' ' + c.sorte;
    if (c.f === 'coupe') return 'coupe ' + c.pos;
    return 'partage ' + (c.parts.every(function (x) { return x === c.parts[0]; }) ? 'juste' : 'injuste');
  }
  function partageJuste(c) { return c.parts.every(function (x) { return x === c.parts[0]; }); }
  function ecrit(S) { return S.haut !== '' && S.bas !== ''; }

  function juge(d, S) {
    var i, a, b, n;
    switch (d.type) {
      case 'partage': {
        var cs = d.amis.map(function (x, j) { return compte(S.lieu, j); }), g = GARN[d.sorte];
        if (compte(S.lieu, -1) > 0) return { ok: false, aide: 'Il reste des ' + g.des + ' dans le bol. Donne-les ' + (g.f ? 'toutes' : 'tous') + NB + '!' };
        var mx = 0, mn = 0; cs.forEach(function (c, j) { if (c > cs[mx]) mx = j; if (c < cs[mn]) mn = j; });
        if (cs[mx] !== cs[mn]) return { ok: false, aide: cap(AMIS[d.amis[mx]].le) + ' en a plus que ' + AMIS[d.amis[mn]].le + '. Ce n’est pas juste' + NB + '! Donne-leur-en autant.', triste: mn };
        return { ok: true, mot: d.fin || 'Chacun en a ' + NOMBRES[cs[0]] + '. C’est un partage juste' + NB + '!' };
      }
      case 'coupe': {
        var milieu = (d.pas - 1) / 2;
        if (S.pos === milieu) return { ok: true, mot: 'Deux moitiés pareilles' + NB + '!' };
        var cote = d.sens === 'v' ? (S.pos < milieu ? 'de droite' : 'de gauche') : (S.pos < milieu ? 'du bas' : 'du haut');
        return { ok: false, aide: 'Le morceau ' + cote + ' est plus gros. Glisse le couteau bien au milieu.' };
      }
      case 'choisir': {
        if (S.rep === d.bon) return { ok: true, mot: d.but === 'juste' ? 'Ils en ont autant' + NB + ': c’est juste.' : d.but === 'coupe' ? 'Deux moitiés pareilles' + NB + '!' : '' };
        if (S.rep < 0 || S.rep >= d.cartes.length) return { ok: false, aide: 'Touche une image.' };
        var c = d.cartes[S.rep];
        if (d.but === 'juste') { var pl = c.parts[0] > c.parts[1] ? 0 : 1; return { ok: false, aide: 'Ici, ' + AMIS[c.amis[pl]].le + ' en a plus que ' + AMIS[c.amis[1 - pl]].le + '. Ce n’est pas juste. Cherche encore' + NB + '!' }; }
        if (d.but === 'coupe') return { ok: false, aide: 'Ici, il y a un gros morceau et un petit morceau. Cherche encore' + NB + '!' };
        return { ok: false, aide: 'Ça, c’est ' + nomCarte(c) + '. Cherche encore' + NB + '!' };
      }
      case 'juste': {
        var jst = partageJuste(d.carte), am = d.carte.amis;
        if (S.rep === null) return { ok: false, aide: 'Touche «' + NB + 'Juste' + NB + '» ou «' + NB + 'Pas juste' + NB + '».' };
        if (S.rep === jst) return { ok: true, mot: jst ? 'Ils en ont autant' + NB + ': c’est juste.' : 'Bien vu' + NB + '! Ce n’est pas juste' + NB + ': ils n’en ont pas autant.' };
        if (jst) return { ok: false, aide: 'Regarde bien' + NB + ': ' + listeAmis(am) + ' en ont autant. C’est juste.' };
        var plus = d.carte.parts[0] > d.carte.parts[1] ? 0 : 1;
        return { ok: false, aide: 'Regarde bien' + NB + ': ' + AMIS[am[plus]].le + ' en a plus que ' + AMIS[am[1 - plus]].le + '. Ce n’est pas juste.' };
      }
      case 'recompose': {
        for (i = 0; i < d.pieces.length; i++) if (S.lieu[i] !== d.pieces[i].plat) return { ok: false, aide: S.lieu[i] < 0 ? 'Il reste des parts sur la table.' : 'Cette part n’est pas dans le bon plat.' };
        var p0 = d.plats[d.plats.length - 1];
        return { ok: true, mot: d.plats.length > 1 ? 'Tout est réparé' + NB + '!' : (p0.n === 2 ? 'Deux moitiés' : cap(NOMBRES[p0.n]) + ' parts pareilles') + ', ça fait ' + RONDS[p0.sorte].une + ' ' + entier(p0.sorte) + NB + '!' };
      }
      case 'garnir': {
        var sortes = Object.keys(GARN), k;
        for (i = 0; i < sortes.length; i++) {
          k = sortes[i]; a = d.modele[k] || 0; b = compte(S.mis, k);
          if (a !== b) {
            if (d.vu && a) return { ok: false, aide: d.vu[k] === 1 ? 'Pipo a mis ' + GARN[k].un + '. Le double, c’est une, et encore une.'.replace(/une/g, GARN[k].f ? 'une' : 'un') : 'Pipo a mis ' + d.vu[k] + ' ' + GARN[k].des + '. Le double, c’est ' + d.vu[k] + ', et encore ' + d.vu[k] + '.' };
            if (!a) return { ok: false, aide: 'Pipo n’a pas mis ' + GARN[k].de + ' sur sa pizza. Enlève-les.' };
            return { ok: false, aide: 'Pipo a mis ' + a + ' ' + GARN[k].des + '. Toi, tu ' + (b ? 'en as mis ' + (b === 1 ? (GARN[k].f ? 'une' : 'un') : b) : 'n’en as pas mis') + '. ' + (b < a ? 'Il en manque' + NB + '!' : 'Il y en a trop' + NB + '!') };
          }
        }
        return { ok: true, mot: d.fin || 'Les deux pizzas ont autant de garniture.' };
      }
      case 'servir': {
        n = S.n;
        if (!n) return { ok: false, aide: 'Coupe d’abord en parts égales' + NB + ': choisis un couteau.' };
        if (egal(S.k, n, d.num, d.den)) {
          if (S.k === d.num && n === d.den) return { ok: true, mot: d.modele ? 'C’est la même part.' : '' };
          return { ok: true, mot: '{' + S.k + '/' + n + '}, c’est autant que {' + d.num + '/' + d.den + '}.' };
        }
        if ((n * d.num) % d.den !== 0) return { ok: false, aide: 'Avec des ' + PARTS[n] + (n === 3 ? '' : 's') + ', on ne peut pas faire {' + d.num + '/' + d.den + '}. Choisis une autre coupe.' };
        // la consigne n'est plus à l'écran : l'aide redit la commande
        var cmd = 'Il faut {' + d.num + '/' + d.den + '}';
        if (S.k === 0) return { ok: false, aide: 'L’assiette est vide' + NB + '! Glisse des parts dedans. ' + cmd + '.' };
        return { ok: false, aide: S.k * d.den > d.num * n ? 'C’est trop' + NB + ': tu as servi {' + S.k + '/' + n + '}. ' + cmd + NB + ': reprends des parts.' : 'Ce n’est pas assez' + NB + ': tu as servi {' + S.k + '/' + n + '}. ' + cmd + NB + ': ajoute des parts.' };
      }
      case 'qcm': {
        if (d.mot) return S.rep === d.bon ? { ok: true, mot: d.mot } : { ok: false, aide: d.aide };
        if (S.rep === d.bon) return { ok: true, mot: 'Il reste ' + d.num + (d.num > 1 ? ' parts' : ' part') + ' sur ' + d.den + NB + ': {' + d.num + '/' + d.den + '}.' };
        return { ok: false, aide: 'Compte bien' + NB + ': en bas, le nombre de parts en tout' + NB + '; en haut, celles qui restent.' };
      }
      case 'nombre':
        if (S.haut === '') return { ok: false, aide: 'Écris ta réponse avec les chiffres.' };
        return +S.haut === d.rep ? { ok: true, mot: d.mot } : { ok: false, aide: d.aide };
      case 'calcul': {
        if (!ecrit(S)) return { ok: false, aide: 'Écris un nombre en haut et un nombre en bas.' };
        a = +S.haut; b = +S.bas;
        if (!(b > 0 && egal(a, b, d.num, d.den))) return { ok: false, aide: d.aide };
        if (d.exact && b !== d.den) return { ok: false, proche: true, aide: 'C’est bien égal' + NB + '! Mais on cherche ' + (/Simplifie/.test(d.dit) ? 'la plus simple' + NB + ': continue à diviser.' : 'des ' + desParts(d.den) + NB + ': en bas, il faut ' + d.den + '.') };
        return { ok: true, mot: d.mot };
      }
      case 'ecrire': {
        if (!ecrit(S)) return { ok: false, aide: 'Écris un nombre en haut et un nombre en bas.' };
        a = +S.haut; b = +S.bas;
        if (b > 0 && egal(a, b, d.num, d.den)) return { ok: true, mot: a === d.num ? '' : '{' + a + '/' + b + '}, c’est autant que {' + d.num + '/' + d.den + '}.' };
        if (a === d.den && b === d.num) return { ok: false, aide: 'C’est à l’envers' + NB + '! En bas, toutes les parts' + NB + ': ' + d.den + '. En haut, celles qui restent.' };
        if (b !== d.den) return { ok: false, aide: 'En bas, on écrit le nombre de parts en tout. Compte-les toutes, même celles qui sont parties.' };
        return { ok: false, aide: 'En haut, on écrit le nombre de parts qui restent. Compte-les bien.' };
      }
      case 'comparer': {
        var gauche = d.g[0] * d.dr[1], droite = d.dr[0] * d.g[1], bonne = gauche > droite ? 'g' : gauche < droite ? 'd' : '=';
        if (S.rep === bonne) {
          return { ok: true, mot: bonne === '=' ? '{' + d.g[0] + '/' + d.g[1] + '} = {' + d.dr[0] + '/' + d.dr[1] + '}' + NB + ': c’est la même part.'
            : (bonne === 'g' ? '{' + d.g[0] + '/' + d.g[1] + '} est plus grand que {' + d.dr[0] + '/' + d.dr[1] + '}.' : '{' + d.dr[0] + '/' + d.dr[1] + '} est plus grand que {' + d.g[0] + '/' + d.g[1] + '}.') };
        }
        if (S.rep === '') return { ok: false, aide: 'Touche une assiette, ou le signe «' + NB + '=' + NB + '».' };
        if (d.aide) return { ok: false, aide: d.aide };
        return { ok: false, aide: bonne === '=' ? 'Regarde les dessins' + NB + ': les deux parts sont aussi grandes l’une que l’autre.' : d.g[1] !== d.dr[1] && d.g[0] === d.dr[0] ? 'Regarde les dessins' + NB + ': plus on coupe de parts, plus chaque part est petite.' : 'Regarde les dessins' + NB + ': quelle part est la plus grande' + NB + '?' };
      }
      case 'quantite': {
        n = compte(S.sur, true); var par = d.total / d.den, but = par * d.num, g2 = GARN[d.sorte];
        if (n === but) return { ok: true, mot: d.fin ? d.fin : d.num === 1 ? '{1/' + d.den + '} de ' + d.total + ', c’est ' + but + '.' : '{' + d.num + '/' + d.den + '} de ' + d.total + ', c’est ' + but + '.' };
        return { ok: false, aide: 'Partage les ' + d.total + ' ' + g2.des + ' en ' + d.den + ' paquets égaux. ' + (d.num === 1 ? 'Il faut un seul paquet.' : 'Il faut ' + NOMBRES[d.num] + ' paquets.'), groupes: true };
      }
      case 'addition': {
        if (S.a < d.a || S.b < d.b) return { ok: false, aide: 'Glisse d’abord toutes les parts dans le grand plat.' };
        if (!ecrit(S)) return { ok: false, aide: 'Écris un nombre en haut et un nombre en bas.' };
        a = +S.haut; b = +S.bas; var s = d.a + d.b;
        if (b > 0 && egal(a, b, s, d.den)) return { ok: true, mot: s === d.den ? '{' + s + '/' + d.den + '}, c’est ' + RONDS[d.sorte].une + ' ' + entier(d.sorte) + NB + '!' : '{' + d.a + '/' + d.den + '} + {' + d.b + '/' + d.den + '} = {' + s + '/' + d.den + '}' };
        if (b === 2 * d.den) return { ok: false, aide: 'Les parts sont toujours des ' + PARTS[d.den] + (d.den === 3 ? '' : 's') + NB + ': en bas, on garde ' + d.den + '. On additionne seulement les nombres du haut.' };
        if (b !== d.den) return { ok: false, aide: 'En bas, on garde ' + d.den + NB + ': ce sont des ' + PARTS[d.den] + (d.den === 3 ? '' : 's') + '.' };
        return { ok: false, aide: 'Compte les parts dans le grand plat' + NB + ': ' + d.a + ' et encore ' + d.b + '.' };
      }
      case 'reste': {
        var R3 = RONDS[d.sorte], r3 = d.a - d.b;
        if (S.k < d.b) return { ok: false, aide: 'Donne d’abord ' + (d.b > 1 ? NOMBRES[d.b] + ' parts ' : 'une part ') + AMIS[d.ami].au + '.' };
        if (!ecrit(S)) return { ok: false, aide: 'Écris un nombre en haut et un nombre en bas.' };
        a = +S.haut; b = +S.bas;
        if (b > 0 && egal(a, b, r3, d.den)) return { ok: true, mot: '{' + d.a + '/' + d.den + '} \u2212 {' + d.b + '/' + d.den + '} = {' + r3 + '/' + d.den + '}' };
        if (b !== d.den) return { ok: false, aide: 'En bas, on garde ' + d.den + NB + ': ce sont des ' + desParts(d.den) + '.' };
        return { ok: false, aide: 'En haut, compte les parts ' + R3.de + ' qui restent.' };
      }
      case 'ranger': {
        for (i = 1, a = S.ordre.length === d.cartes.length; i < S.ordre.length; i++) if (d.cartes[S.ordre[i - 1]][0] * d.cartes[S.ordre[i]][1] >= d.cartes[S.ordre[i]][0] * d.cartes[S.ordre[i - 1]][1]) a = false;
        return a ? { ok: true, mot: d.fin } : { ok: false, aide: d.aide };
      }
      case 'bande': {
        if (egal(S.pos, d.grad, d.num, d.den)) return { ok: true, mot: d.grad !== d.den ? '{' + d.num + '/' + d.den + '} = {' + S.pos + '/' + d.grad + '}' : '' };
        var cible = d.num * d.grad / d.den;
        if (d.grad !== d.den) return { ok: false, aide: 'La bande est coupée en ' + d.grad + '. {1/' + d.den + '}, c’est ' + (d.grad / d.den) + ' petits morceaux. Compte depuis 0.' };
        return { ok: false, aide: 'Entre 0 et 1, il y a ' + d.grad + ' morceaux égaux. Compte ' + cible + ' morceau' + (cible > 1 ? 'x' : '') + ' en partant de 0.' };
      }
    }
    return { ok: false, aide: '' };
  }

  /* ───────── une solution, et des erreurs voisines ───────── */
  function chiffres(S, a, b) { S.haut = String(a); S.bas = String(b); return S; }
  function resoudre(d) {
    var S = init(d), i;
    switch (d.type) {
      case 'partage': S.lieu = S.lieu.map(function (x, j) { return j % d.amis.length; }); break;
      case 'coupe': S.pos = (d.pas - 1) / 2; break;
      case 'choisir': case 'qcm': S.rep = d.bon; break;
      case 'juste': S.rep = partageJuste(d.carte); break;
      case 'recompose': S.lieu = d.pieces.map(function (p) { return p.plat; }); break;
      case 'garnir': Object.keys(d.modele).forEach(function (k) { for (i = 0; i < d.modele[k]; i++) S.mis.push(k); }); break;
      case 'servir':
        if (!d.fixe) S.n = d.coupes.indexOf(d.den) >= 0 ? d.den : d.coupes.filter(function (n) { return (n * d.num) % d.den === 0; })[0];
        S.k = S.n * d.num / d.den; break;
      case 'ecrire': case 'calcul': chiffres(S, d.num, d.den); break;
      case 'nombre': S.haut = String(d.rep); break;
      case 'comparer': { var g = d.g[0] * d.dr[1], dr = d.dr[0] * d.g[1]; S.rep = g > dr ? 'g' : g < dr ? 'd' : '='; break; }
      case 'quantite': for (i = 0; i < d.total * d.num / d.den; i++) S.sur[i] = true; break;
      case 'addition': S.a = d.a; S.b = d.b; chiffres(S, d.a + d.b, d.den); break;
      case 'reste': S.k = d.b; chiffres(S, d.a - d.b, d.den); break;
      case 'ranger': S.ordre = d.cartes.map(function (c, j) { return j; }).sort(function (x, y) { return d.cartes[x][0] / d.cartes[x][1] - d.cartes[y][0] / d.cartes[y][1]; }); break;
      case 'bande': S.pos = d.num * d.grad / d.den; break;
    }
    return S;
  }
  function faux(d) {
    var t = [init(d)], S = resoudre(d), F;
    function copie(x) { return JSON.parse(JSON.stringify(x)); }
    switch (d.type) {
      case 'partage': F = copie(S); F.lieu[0] = (F.lieu[0] + 1) % d.amis.length; t.push(F); F = copie(S); F.lieu[1] = -1; t.push(F); break;
      case 'coupe': [-1, 1, -3, 3].forEach(function (x) { F = copie(S); F.pos += x; t.push(F); }); break;
      case 'choisir': d.cartes.forEach(function (c, i) { if (i !== d.bon) { F = copie(S); F.rep = i; t.push(F); } }); break;
      case 'qcm': d.choix.forEach(function (c, i) { if (i !== d.bon) { F = copie(S); F.rep = i; t.push(F); } }); break;
      case 'juste': F = copie(S); F.rep = !F.rep; t.push(F); break;
      case 'recompose': F = copie(S); F.lieu[0] = -1; t.push(F); if (d.plats.length > 1) { F = copie(S); F.lieu[0] = 1 - F.lieu[0]; t.push(F); } break;
      case 'garnir': F = copie(S); F.mis.pop(); t.push(F); F = copie(S); F.mis.push(F.mis[0]); t.push(F); F = copie(S); F.mis.push(Object.keys(GARN).filter(function (k) { return !d.modele[k]; })[0]); t.push(F); break;
      case 'servir': F = copie(S); F.k--; t.push(F); F = copie(S); F.k++; if (F.k <= F.n) t.push(F);
        if (!d.fixe) d.coupes.forEach(function (n) { if ((n * d.num) % d.den) { t.push({ n: n, k: 1 }); } }); break;
      case 'nombre': [d.rep + 1, d.rep - 1, d.rep * 10].forEach(function (x) { F = copie(S); F.haut = String(x); t.push(F); }); break;
      case 'calcul': t.push(chiffres(copie(S), d.num, d.den + 1)); t.push(chiffres(copie(S), d.num + 1, d.den)); t.push(chiffres(copie(S), d.num, 0)); if (d.exact) t.push(chiffres(copie(S), 2 * d.num, 2 * d.den)); break;
      case 'ecrire': t.push(chiffres(copie(S), d.den, d.num)); t.push(chiffres(copie(S), d.num, d.den + 1)); t.push(chiffres(copie(S), d.num + 1, d.den)); t.push(chiffres(copie(S), d.num, 0)); break;
      case 'comparer': ['g', 'd', '='].forEach(function (x) { if (x !== S.rep) { F = copie(S); F.rep = x; t.push(F); } }); break;
      case 'quantite': F = copie(S); F.sur[d.total - 1] = true; t.push(F); F = copie(S); F.sur[0] = false; t.push(F); F = copie(S); F.sur = F.sur.map(function () { return true; }); t.push(F); break;
      case 'addition': t.push(chiffres(copie(S), d.a + d.b, 2 * d.den)); t.push(chiffres(copie(S), d.a + d.b + 1, d.den)); t.push(chiffres(copie(S), d.a, d.den + 1)); F = copie(S); F.a = 0; t.push(F); break;
      case 'reste': t.push(chiffres(copie(S), d.a, d.den)); t.push(chiffres(copie(S), d.a - d.b, d.den + 1)); F = copie(S); F.k = d.b - 1; t.push(F); break;
      case 'ranger': F = copie(S); F.ordre.reverse(); t.push(F); F = copie(S); F.ordre.pop(); t.push(F); F = copie(S); F.ordre.unshift(F.ordre.splice(1, 1)[0]); t.push(F); break;
      case 'bande': F = copie(S); F.pos--; t.push(F); F = copie(S); F.pos++; t.push(F); break;
    }
    return t;
  }

  var F = { NB: NB, ACT: ACT, GRANDS: GRANDS, NEUVES: NEUVES, MARCHES: MARCHES, ageDe: ageDe, etape: etape, marche0: marche0, DES: DES, liste: liste, GARN: GARN, RONDS: RONDS, AMIS: AMIS, OBJETS: OBJETS, PARTS: PARTS, NOMBRES: NOMBRES, mots: mots, html: html, voix: voix, defis: defis, init: init, juge: juge, resoudre: resoudre, faux: faux,
    partageJuste: partageJuste, valeurCarte: valeurCarte, nomCarte: nomCarte, egal: egal, pgcd: pgcd, alea: alea, encours: null };
  if (typeof module !== 'undefined' && module.exports) module.exports = F; else racine.Fractions = F;
})(typeof window !== 'undefined' ? window : this);
